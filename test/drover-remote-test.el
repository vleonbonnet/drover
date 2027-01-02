;;; drover-remote-test.el --- Tests of drover across hosts  -*- lexical-binding: t; -*-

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

;; Records on the wire, the owner's revisions, the choice of a
;; connection, and two batch Emacs through 127.0.0.1: this one, the
;; host `viewer', and an agent (test/drover-remote-agent.el), the host
;; `agent', each serving fake sessions.  Skipped without a spyglass with
;; channels on the load path (SPYGLASS_EL in the Makefile).

;;; Code:

(require 'drover-test-helpers)
(require 'drover-brief)
(require 'drover-remote)
(require 'drover-remote-schedule)
(require 'drover-links)
(require 'drover-list)
(require 'drover-prompt)
(require 'drover-search)
(require 'drover-summary)
(require 'drover-review)
(require 'drover-remote-conversation)
(require 'drover-transcript-fixtures)
(require 'spyglass nil t)

(defvar drover-budget-sources)
(defvar drover-budget--budgets)
(defvar drover-budget--peers)
(defvar drover-budget--unheard)
(defvar drover-budget--loaded)
(defvar drover-budget--timer)
(defvar drover-budget-fetch-function)
(defvar drover-notify-function)
(declare-function drover-budget-mode "drover-budget" (&optional arg))

(defun drover-remote-test--available-p ()
  "Return non-nil when spyglass, with its channels and `spyglass-reconnect', is loaded."
  (and (featurep 'spyglass-channel) (fboundp 'spyglass-reconnect)))

;;;; Waiting

(defun drover-remote-test-step ()
  "Process events until the next timer is due, 10 ms at most."
  (let* ((timer (car timer-list))
         (until (and timer (timer-until timer nil))))
    (accept-process-output nil (max 0.001 (min 0.01 (or until 0.01))))))

(defun drover-remote-test-wait (predicate &optional timeout)
  "Process events until PREDICATE returns non-nil or TIMEOUT seconds pass.
Return PREDICATE's last value; TIMEOUT defaults to 20 seconds."
  (let ((end (+ (float-time) (or timeout 20))) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) end))
      (drover-remote-test-step))
    value))

(defun drover-remote-test-settle (&optional seconds)
  "Process events for SECONDS, 0.2 by default."
  (let ((end (+ (float-time) (or seconds 0.2))))
    (while (< (float-time) end) (drover-remote-test-step))))

(defun drover-remote-test-made-anew ()
  "Have this host's remote layer find its state of another version, and wait until it restarted.
The state is as drover's files loaded anew leave one whose layout is not
known: none until the layer restarts in place, from a timer."
  (setf (drover-remote--state-stamp drover-remote--state) 'older)
  (should-not (drover-remote--current))
  (should (drover-remote-test-wait #'drover-remote--current 5)))

;;;; The agent

(defvar drover-remote-test-agent-name "agent"
  "The host name of the agent.")

(defvar drover-remote-test--agent nil
  "The process of the agent, or nil.
It holds its host's name (`host'), its directory, DROVER_AGENT_DIR
\(`dir'), and the lines it printed, newest first (`lines').")

(defvar drover-remote-test--others nil
  "The processes of the agents started beside the agent, as it holds them.")

(defun drover-remote-test--agent-filter (process output)
  "Keep the lines of OUTPUT on PROCESS, an agent, newest first."
  (let ((text (concat (process-get process 'pending) output))
        (lines (process-get process 'lines)))
    (while (string-match "\n" text)
      (push (string-trim-right (substring text 0 (match-beginning 0)) "\r") lines)
      (setq text (substring text (match-end 0))))
    (process-put process 'lines lines)
    (process-put process 'pending text)))

(defun drover-remote-test--ready (process seconds)
  "Wait SECONDS at most for the agent PROCESS to listen; signal an error if it does not."
  (let ((ready (lambda () (seq-some (lambda (line) (string-prefix-p "DROVER-AGENT READY" line))
                                    (process-get process 'lines)))))
    (drover-remote-test-wait (lambda () (or (funcall ready) (not (process-live-p process)))) seconds)
    (unless (funcall ready)
      (error "The agent did not start: %S" (seq-take (process-get process 'lines) 20)))))

(defun drover-remote-test--load-path ()
  "Return the -L arguments the agent needs: drover, its tests, opencode.el, spyglass."
  (mapcan (lambda (library) (list "-L" (file-name-directory (locate-library library))))
          '("drover-core" "drover-remote-agent" "opencode-look" "spyglass"
            ;; What reviews load: magit-section and what it needs.
            "magit-section" "compat" "cond-let" "llama"
            ;; What budgets show in.
            "global-status")))

(defun drover-remote-test--launch (dir host peers)
  "Start an agent as HOST in DIR, knowing PEERS; return its process once it listens.
PEERS is a comma-separated list of the names of hosts it knows."
  (setq dir (file-name-as-directory dir))
  (make-directory dir t)
  ;; Left by an agent that was killed before it quit.
  (when (file-exists-p (expand-file-name "quit" dir))
    (delete-file (expand-file-name "quit" dir)))
  (let* ((process-environment (append (list (concat "DROVER_AGENT_DIR=" dir)
                                            (concat "DROVER_AGENT_HOST=" host)
                                            (concat "DROVER_AGENT_PEERS=" (or peers "")))
                                      process-environment))
         (process (make-process
                   :name (concat "drover-" host) :connection-type 'pipe :noquery t
                   :command (list "sh" "-c"
                                  (concat "trap '' PIPE; exec timeout 300 "
                                          (mapconcat #'shell-quote-argument
                                                     (append (drover-test-emacs-command)
                                                             (drover-remote-test--load-path)
                                                             (list "--eval" "(setq load-prefer-newer t)"
                                                                   "-l" "drover-remote-agent"
                                                                   "-f" "drover-remote-agent-main"))
                                                     " ")))
                   :filter #'drover-remote-test--agent-filter)))
    (process-put process 'host host)
    (process-put process 'dir dir)
    (drover-remote-test--ready process 60)
    process))

(defun drover-remote-test-start-agent (dir &optional host peers)
  "Start the agent as HOST, \"agent\" by default, in DIR's \"agent/\", knowing PEERS.
PEERS is a comma-separated list of the names of hosts it knows.
Return the agent's registration file once it listens."
  (setq drover-remote-test--agent
        (drover-remote-test--launch (expand-file-name "agent" dir) (or host "agent") peers))
  (expand-file-name "server.json" (process-get drover-remote-test--agent 'dir)))

(defun drover-remote-test-start-another (dir host &optional peers)
  "Start another agent beside the agent, as HOST, in DIR's HOST/, knowing PEERS.
Commands go to it with `drover-remote-test-agent-name' bound to HOST;
`drover-remote-test-stop-agent' stops it too.  Return its registration
file once it listens."
  (let ((process (drover-remote-test--launch (expand-file-name host dir) host peers)))
    (push process drover-remote-test--others)
    (expand-file-name "server.json" (process-get process 'dir))))

(defun drover-remote-test--stop (process)
  "Stop the agent PROCESS: asked to quit, through its link or else its file, else killed.
With DROVER_REMOTE_TEST_DEBUG set, print what it printed."
  (let ((drover-remote-test-agent-name (or (process-get process 'host) drover-remote-test-agent-name))
        (dir (process-get process 'dir)))
    (when (getenv "DROVER_REMOTE_TEST_DEBUG")
      (message "%s said:\n%s" drover-remote-test-agent-name
               (string-join (reverse (process-get process 'lines)) "\n")))
    (when (process-live-p process)
      (when (and (drover-remote--current) (drover-remote-test--agent-connection))
        (ignore-errors (drover-remote-test-command "quit"))
        (drover-remote-test-wait (lambda () (not (process-live-p process))) 5))
      ;; Its Emacs exits as told, running `kill-emacs-hook', which
      ;; deletes its temporary files: a signal would skip it on Windows.
      (when (and dir (process-live-p process))
        (write-region "" nil (expand-file-name "quit" dir) nil 'silent)
        (drover-remote-test-wait (lambda () (not (process-live-p process))) 5))
      (when (process-live-p process)
        (delete-process process)))))

(defun drover-remote-test-stop-agent ()
  "Stop the agent and those started beside it (see `drover-remote-test--stop')."
  (dolist (process (delq nil (cons drover-remote-test--agent drover-remote-test--others)))
    (drover-remote-test--stop process))
  (setq drover-remote-test--agent nil
        drover-remote-test--others nil))

(defun drover-remote-test--agent-connection ()
  "Return a live connection to the agent's Emacs."
  (when-let* ((peer (drover-remote--peer drover-remote-test-agent-name)))
    (or (drover-remote--peer-connection peer)
        (seq-find #'spyglass-connection-live-p
                  (mapcar #'car (drover-remote--peer-candidates peer))))))

(defun drover-remote-test-command (op &rest args)
  "Have the agent run OP with ARGS, a plist; return its answer."
  (drover-remote-test-wait #'drover-remote-test--agent-connection 20)
  (let ((connection (or (drover-remote-test--agent-connection) (error "Not connected to the agent")))
        (answer nil))
    (spyglass-channel-request connection "drover-test" (append (list :op op) args)
                              (lambda (reply error) (setq answer (list :reply reply :error error)))
                              60)
    (drover-remote-test-wait (lambda () answer) 60)
    (when (plist-get answer :error)
      (error "Agent: %s" (plist-get answer :error)))
    (plist-get answer :reply)))

(defun drover-remote-test-ran (function)
  "Call FUNCTION; return how long this Emacs ran meanwhile, and its value.
The value is (SECONDS . VALUE): the seconds that passed, less those
Emacs was kept from its timers, as when every processor is busy, which
a timer ticking every tenth of a second tells.  Spyglass and drover
leave that time out of a peer's silence (see
`spyglass-connection-silence'): a bound on how soon a silent peer is
found counts the time this Emacs ran."
  (let* ((start (float-time))
         (last start)
         (kept 0.0)
         (ticker (run-with-timer 0.1 0.1 (lambda ()
                                           (let ((now (float-time)))
                                             (setq kept (+ kept (max 0.0 (- now last 0.1)))
                                                   last now)))))
         (value (unwind-protect (funcall function)
                  (cancel-timer ticker))))
    (cons (- (float-time) start kept) value)))

(defmacro drover-remote-test-frozen (dir &rest body)
  "Run BODY while the agent's Emacs is stuck, then let it go on.
Stuck as by a question a dialog box asks: it reads nothing and runs no
timer, its connections open to the system, so that only the heartbeat
tells, as SIGSTOP stops it, which Windows has not.  DIR is the test's
directory, where the file letting it go on is written."
  (declare (indent 1) (debug t))
  (let ((thaw (make-symbol "thaw")))
    `(let ((,thaw (expand-file-name "thaw" ,dir)))
       (delete-file ,thaw)
       (drover-remote-test-command "freeze" :thaw ,thaw)
       (unwind-protect
           (progn ,@body)
         (write-region "" nil ,thaw nil 'silent)))))

;;;; This host

(defconst drover-remote-test-quick-heartbeat '(1 . 4)
  "The heartbeat of the tests of a peer falling silent, as (INTERVAL . TIMEOUT).
The others keep drover's own, `drover-remote-heartbeat''s standard
value: with every processor busy, as when the tests run eight at once,
an agent Emacs answering its first request of a kind, loading what it
needs, went silent past 2 s, which this heartbeat's twice the interval
takes for a frozen peer.")

(defmacro drover-remote-test-with (sessions &rest body)
  "Run BODY as the host `viewer' serving SESSIONS of the fake backend.
`dir' is a fresh directory, deleted after, with this host's spyglass
registration; the agent, if BODY starts one, is stopped after.  Peers
have drover's own heartbeat; a test of silent peers sets
`drover-remote-heartbeat', bound here, to
`drover-remote-test-quick-heartbeat' before it connects."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (drover-remote-test--available-p))
     (drover-test-with-backend ,sessions
       (let* ((dir (file-name-as-directory (make-temp-file "drover-remote-test" t)))
              (spyglass-registration-file (expand-file-name "server.json" dir))
              (drover-host "viewer")
              (drover-host-aliases nil)
              (drover-refresh-delay 0.02)
              (drover-remote-standby-delay 1)
              (drover-remote-heartbeat (eval (car (get 'drover-remote-heartbeat 'standard-value)) t))
              (drover-remote-accept-unknown nil)
              (drover-remote-peers nil)
              (drover-group-by nil)
              (spyglass-error-functions
               (list (lambda (_connection message) (message "spyglass: %s" message)))))
         (unwind-protect
             (progn ,@body)
           (drover-remote-test-stop-agent)
           (drover-remote-mode -1)
           (dolist (connection (spyglass-connections))
             (ignore-errors (spyglass-disconnect connection)))
           (spyglass-server-stop)
           (drover-remote-test-settle 0.05)
           (delete-directory dir t))))))

(defun drover-remote-test-connect (registration &rest properties)
  "Dial the agent through REGISTRATION, a file, with PROPERTIES; wait for it."
  (setq drover-remote-peers `(("agent" :dial t :local ,registration ,@properties)))
  (drover-remote-mode 1)
  (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
  (should (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))

(defun drover-remote-test-remote (&optional host)
  "Return the sessions of HOST, \"agent\" by default, in this host's index, by id."
  (let ((host (or host drover-remote-test-agent-name)))
    (seq-sort-by (lambda (session) (format "%s" (cdr (drover-session-id session)))) #'string<
                 (seq-filter (lambda (session) (equal (drover-session-host session) host))
                             (drover-index-sessions)))))

(defun drover-remote-test-synced (count &optional predicate)
  "Wait until the index holds COUNT sessions of the agent, all satisfying PREDICATE."
  (drover-remote-test-wait
   (lambda ()
     (drover-changed-now)
     (let ((sessions (drover-remote-test-remote)))
       (and (= (length sessions) count)
            (or (null predicate) (seq-every-p predicate sessions))))))
  (should (= (length (drover-remote-test-remote)) count)))

(defun drover-remote-test-stats (&optional name)
  "Return this host's measures of the peer NAME, \"agent\" by default."
  (drover-remote-peer-stats (or name drover-remote-test-agent-name)))

;;;; Records on the wire

(defun drover-remote-test--roundtrip (record &optional key parent offset)
  "Return RECORD encoded, through JSON, and decoded as the host `core' would."
  (let* ((key (or key (drover-session-key record)))
         (bytes (spyglass-channel-encode (drover-remote-encode-record key record parent))))
    (drover-remote-decode-record (spyglass-channel-decode bytes) "core" 'remote:core (or offset 0))))

(ert-deftest drover-remote-test-request-call-travels ()
  "A permission's call travels with its record: the tool's name, its arguments and what it acts on, bounded."
  (skip-unless (drover-remote-test--available-p))
  (let* ((record (drover-session-create
                  :backend 'claude-code-ide :id "terminal-1" :title "Clean the build" :status 'waiting
                  :engine 'claude-code :engine-id "8e8bf949-3d1e-4b41-a6ad-08bb657c7c57"
                  :requests (list (append (list :kind 'permission :summary "Claude needs your permission to use Bash")
                                          (drover-request-call "Bash"
                                                               '((command . "rm -rf build") (description . "Clean")
                                                                 (timeout . 5000) (run_in_background . :false))
                                                               '("rm -rf build")))
                                  (list :kind 'question :summary "Which?"))))
         (wire (drover-remote-encode-record (drover-session-key record) record nil))
         (json (json-parse-string (decode-coding-string (spyglass-channel-encode wire) 'utf-8)
                                  :object-type 'alist :false-object :false)))
    ;; As a phone receives it: an object a request, the call's fields beside its kind and summary.
    (should (equal (append (alist-get 'requests json) nil)
                   '(((kind . "permission") (summary . "Claude needs your permission to use Bash")
                      (action . "Bash") (resources . ["rm -rf build"])
                      (input (command . "rm -rf build") (description . "Clean") (timeout . 5000)
                             (run_in_background . :false)))
                     ((kind . "question") (summary . "Which?")))))
    ;; And as a host keeps it.
    (should (equal (drover-session-requests (drover-remote-test--roundtrip record))
                   '((:kind permission :summary "Claude needs your permission to use Bash" :action "Bash"
                      :input (("command" . "rm -rf build") ("description" . "Clean") ("timeout" . 5000)
                              ("run_in_background" . :false))
                      :resources ("rm -rf build"))
                     (:kind question :summary "Which?"))))
    ;; What a peer sends is checked and bounded: names that are none, too many arguments, long values.
    (let ((call (drover-remote--read-call
                 (list :kind "permission" :action (make-string 500 ?a)
                       :resources (vconcat (make-list 30 (make-string 900 ?r)) [7])
                       :input (append (list :ok "fine" (intern ":bad name") "dropped" :nested (list :a 1)
                                            :long (make-string 9000 ?x))
                                      (mapcan (lambda (index) (list (intern (format ":k%d" index)) index))
                                              (number-sequence 1 40)))))))
      (should (length< (plist-get call :action) 202))
      (should (length= (plist-get call :resources) 8))
      (should (length< (car (plist-get call :resources)) 402))
      (should (length= (plist-get call :input) drover-call-arguments))
      (should (equal (alist-get "ok" (plist-get call :input) nil nil #'equal) "fine"))
      (should-not (assoc "bad name" (plist-get call :input)))
      (should (length< (alist-get "long" (plist-get call :input) nil nil #'equal) (+ 2 drover-call-argument-limit))))
    (should-not (drover-remote--read-call (list :kind "permission" :summary "Edit" :input "no" :resources "no")))))

(ert-deftest drover-remote-test-record-roundtrip ()
  "Every slot travels, faces kept and sanitized, times moved by the clock offset."
  (skip-unless (drover-remote-test--available-p))
  (let* ((agent (propertize "plan" 'face '(:foreground "red") 'display '(image :file "/x")))
         (record (drover-session-create
                  :backend 'opencode :id "ses_1" :title "Fix it" :directory "/work/" :project "work"
                  :branch "dev" :parent "ses_0" :status 'waiting
                  :requests '((:kind question :summary "Which?") (:kind permission :summary "Edit"))
                  :since 100.0 :updated 200.5 :created 50 :agent "plan" :model "Opus 5.5"
                  :effort "high" :effort-default t :provider (propertize "P" 'face 'bold)
                  :provider-name "Prov" :context-tokens 5000 :context-limit 200000
                  :context-tier '(near 200000 "2×") :detail "Busy\nreally" :engine 'opencode
                  :engine-id "ses_1" :cache-expires 400.0 :cache-ttl 300 :cache-tokens 10
                  :cache-prompt-tokens 20 :agent-display agent :context-estimated t :archived 300.0
                  :changes '(12 nil 3) :background '("Probe" "npm run dev") :background-work t
                  :unwatched t))
         (decoded (drover-remote-test--roundtrip record nil '(opencode . "ses_0") 10)))
    (should (equal (drover-session-id decoded) '(opencode . "ses_1")))
    (should (eq (drover-session-backend decoded) 'remote:core))
    (should (equal (drover-session-host decoded) "core"))
    (should (eq (drover-session-origin decoded) 'opencode))
    (should (equal (drover-session-parent decoded) '(opencode . "ses_0")))
    (should (equal (drover-session-key decoded) '(remote:core opencode . "ses_1")))
    (should (equal (drover-session-engine-key decoded) '("core" opencode . "ses_1")))
    (dolist (slot '(title directory project branch status requests agent model effort effort-default
                          provider-name context-tokens context-limit context-tier detail engine
                          engine-id cache-ttl cache-tokens cache-prompt-tokens context-estimated changes
                          background background-work unwatched))
      (should (equal (cl-struct-slot-value 'drover-session slot decoded)
                     (cl-struct-slot-value 'drover-session slot record))))
    ;; The owner's clock is 10 s ahead of this host's.
    (should (= (drover-session-since decoded) 90.0))
    (should (= (drover-session-updated decoded) 190.5))
    (should (= (drover-session-created decoded) 40))
    (should (= (drover-session-cache-expires decoded) 390.0))
    (should (= (drover-session-archived decoded) 290.0))
    ;; OpenCode's caches live 3600.0 seconds: the bar of a peer's session needs it.
    (let ((opencode (drover-remote-test--roundtrip (drover-session-create :backend 'opencode :id "ses_2" :status 'idle
                                                                          :cache-expires 4000.0 :cache-ttl 3600.0)
                                                   nil nil 0)))
      (should (equal (drover-session-cache-ttl opencode) 3600.0))
      (should (= (drover-session-cache-fraction opencode 2200.0) 0.5)))
    (dolist (ttl '(0 -5 -1.5 0.0))
      (should-not (drover-session-cache-ttl
                   (drover-remote-test--roundtrip (drover-session-create :backend 'opencode :id "ses_3" :status 'idle
                                                                         :cache-ttl ttl)
                                                  nil nil 0))))
    (should (equal-including-properties (drover-session-provider decoded) (propertize "P" 'face 'bold)))
    ;; The face stays, the display that would show an image does not.
    (should (equal (get-text-property 0 'face (drover-session-agent-display decoded)) '(:foreground "red")))
    (should-not (get-text-property 0 'display (drover-session-agent-display decoded)))
    ;; Without a parent listed, the record's own, in its backend.
    (should (equal (drover-session-parent (drover-remote-test--roundtrip record)) '(opencode . "ses_0")))))

(ert-deftest drover-remote-test-owner-reads-its-files ()
  "The owner tells the default branch and names the files changed: the viewer reads nothing of its own."
  (skip-unless (drover-remote-test--available-p))
  (let* ((root (file-name-as-directory (make-temp-file "drover-repo" t)))
         (drover--default-branches (make-hash-table :test #'equal))
         (looked nil))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git/refs/remotes/origin" root) t)
          (with-temp-file (expand-file-name ".git/refs/remotes/origin/HEAD" root)
            (insert "ref: refs/remotes/origin/develop\n"))
          (let* ((record (drover-session-create :backend 'opencode :id "s" :directory root :branch "develop"))
                 (encoded (drover-remote-encode-record '(opencode . "s") record)))
            (should (equal (plist-get encoded :default-branch) "develop"))
            ;; Without a branch, no default to tell.
            (should-not (plist-member (drover-remote-encode-record
                                       '(opencode . "s") (drover-session-create :directory root))
                                      :default-branch))
            ;; The viewer takes it, and never looks at its own directory of
            ;; that name, here the same one.
            (let ((bytes (spyglass-channel-encode encoded)))
              (advice-add 'drover--read-git-default-branch :before (lambda (directory) (push directory looked))
                          '((name . drover-remote-test-looked)))
              (clrhash drover--default-branches)
              (let ((decoded (drover-remote-decode-record (spyglass-channel-decode bytes) "core" 'remote:core 0)))
                (should (equal (drover-session-default-branch decoded) "develop"))
                (should (drover-session-default-branch-p decoded))
                (setf (drover-session-branch decoded) "main")
                (should-not (drover-session-default-branch-p decoded))
                (should-not looked)))))
      (advice-remove 'drover--read-git-default-branch 'drover-remote-test-looked)
      (delete-directory root t)))
  ;; Files changed are named relative to the session's directory there.
  (should (equal (plist-get (drover-remote--encode-recap
                             '(:changes (("/work/p/a.el" 1 2) ("/elsewhere/b.el" nil nil))) "/work/p/")
                            :changes)
                 [["a.el" 1 2] ["/elsewhere/b.el" :false :false]]))
  ;; Those of all its turns too.
  (should (equal (plist-get (drover-remote--encode-recap '(:files (("/work/p/a.el" 1 2))) "/work/p/")
                            :files)
                 [["a.el" 1 2]])))

(ert-deftest drover-remote-test-hostile-records ()
  "Records received are checked and bounded, whatever they hold, and never read."
  (skip-unless (drover-remote-test--available-p))
  (let ((huge (make-string 500000 ?x)))
    (cl-flet ((decode (data) (drover-remote-decode-record data "core" 'remote:core 0)))
      (let ((record (decode (list :k ["opencode" "s"] :title (concat huge "\nsecond")
                                  :detail (mapconcat #'identity (make-list 100 huge) "\n")
                                  :requests (vconcat (make-list 50 (list :kind "question" :summary huge)))
                                  :agent-display (list :S huge :p [[0 10 [(:y "face") (:y "bold")]]])))))
        (should (<= (length (drover-session-title record)) (1+ drover-line-limit)))
        (should (<= (length (drover-session-detail record)) (1+ drover-text-limit)))
        (should (= (length (drover-session-requests record)) 20))
        (should (<= (length (plist-get (car (drover-session-requests record)) :summary))
                    (1+ drover-text-limit)))
        (should (<= (length (drover-session-agent-display record)) (1+ drover-line-limit))))
      ;; Wrong types are dropped, unknown statuses idle, unknown members ignored.
      (let ((record (decode (list :k ["opencode" "s"] :title 42 :status "exploded" :since "yesterday"
                                  :context-tokens -5 :engine "Bad Engine!" :requests "no"
                                  :context-tier [1 2] :unknown (list :a 1)))))
        (should (eq (drover-session-status record) 'idle))
        (should-not (drover-session-title record))
        (should-not (drover-session-since record))
        (should-not (drover-session-context-tokens record))
        (should-not (drover-session-engine record))
        (should-not (drover-session-requests record))
        (should-not (drover-session-context-tier record)))
      ;; Work left running: lines, as many as a record holds.
      (let ((record (decode (list :k ["opencode" "s"] :background (vconcat (make-list 50 (concat huge "
x")))))))
        (should (length= (drover-session-background record) drover-background-limit))
        (should (<= (length (car (drover-session-background record))) (1+ drover-line-limit))))
      (should (equal (drover-session-background (decode (list :k ["opencode" "s"] :background [1 "Probe" nil])))
                     '("Probe")))
      (dolist (background (list "Probe" (list "Probe") 42))
        (should-not (drover-session-background (decode (list :k ["opencode" "s"] :background background)))))
      ;; What a session changed: three counts, files counted, a wrong
      ;; count unknown.
      (dolist (changes (list [1 2] [1 2 0] [1 2 -3] [1 2 "3"] "1 2 3" (list 1 2 3)))
        (should-not (drover-session-changes (decode (list :k ["opencode" "s"] :changes changes)))))
      (dolist (changes (list [:false 2 3] [1.5 2 3] [-1 2 3] ["1" 2 3]))
        (should (equal (drover-session-changes (decode (list :k ["opencode" "s"] :changes changes)))
                       '(nil 2 3))))
      ;; No key, or one naming no backend, is no record; nothing is interned
      ;; from a name that is not a short symbol.
      (should-not (decode (list :title "x")))
      (should-not (decode (list :k ["(eval evil)" "s"])))
      (should-not (decode (list :k ["opencode" (list :y "s")])))
      (should-not (decode "not an object"))
      (should-not (intern-soft "(eval evil)"))
      ;; Deep nesting decodes to nothing harmful.
      (let ((deep "x"))
        (dotimes (_ 200) (setq deep (list :c (vector deep deep))))
        (should (decode (list :k ["opencode" "s"] :provider deep)))))))

;;;; The owner's revisions

(defmacro drover-remote-test-owning (sessions &rest body)
  "Run BODY with this host serving SESSIONS, its messages to peers recorded.
`sent' holds the messages sent on fake connections, newest first, as
\(CONNECTION . MESSAGE); `state' is the remote layer's state."
  (declare (indent 1) (debug t))
  `(progn
     (skip-unless (drover-remote-test--available-p))
     (drover-test-with-backend ,sessions
       (let* ((drover-remote--state (drover-remote--state-make :epoch "e1"))
              (state drover-remote--state)
              (drover-remote--held (make-hash-table :test #'equal))
              (sent nil)
              (drover-changed-hook (list #'drover-remote--owner-changed)))
         (drover-index)
         (cl-letf (((symbol-function 'spyglass-connection-live-p) (lambda (_) t))
                   ((symbol-function 'spyglass-channel-send)
                    (lambda (connection _channel message) (push (cons connection message) sent) t)))
           ,@body)))))

(defun drover-remote-test--peer (state name)
  "Return a peer NAME in STATE, without a backend."
  (puthash name (drover-remote--peer-make :name name :records (make-hash-table :test #'equal))
           (drover-remote--state-peers state)))

(ert-deftest drover-remote-test-host-labels ()
  "Peer views and aliases use the same labels as local views, with legacy fallback."
  (let* ((drover-host "reaver")
         (drover-host-aliases '("reaver.local"))
         (drover-host-labels '(("reaver" . "Reaver") ("core" . "Core")))
         (drover-host-label-function #'drover-remote--host-label)
         (drover-remote--state (drover-remote--state-make :order '("core")))
         (peer (drover-remote-test--peer drover-remote--state "core")))
    (setf (drover-remote--peer-properties peer) '(:label "Windows" :aliases ("core.local")))
    (should (equal (drover-host-label nil) "Reaver"))
    (should (equal (drover-host-label "REAVER.local") "Reaver"))
    (should (equal (drover-host-label "core") "Core"))
    (should (equal (drover-host-label "CORE.local") "Core"))
    (should (equal (drover-remote--label peer) "Core"))
    (should (equal (drover-remote--peer-name peer) "core"))
    (let ((drover-host-labels '(("core" . ""))))
      (should (equal (drover-host-label nil) "reaver"))
      (should (equal (drover-host-label "core.local") "Windows"))
      (should (equal (drover-remote--label peer) "Windows"))
      (setf (drover-remote--peer-properties peer) '(:label "" :aliases ("core.local")))
      (should (equal (drover-host-label "core.local") "core"))
      (should (equal (drover-remote--label peer) "core"))
      (should (equal (drover-host-label "unknown") "unknown")))))

(ert-deftest drover-remote-test-revisions ()
  "A snapshot, then updates of what changed, and the changes since a revision held."
  (drover-remote-test-owning (list (drover-test-session "a") (drover-test-session "b"))
    (let ((peer (drover-remote-test--peer state "core"))
          (connection 'c1))
      (drover-remote--subscribe state connection peer (list :epoch nil :rev nil))
      (let* ((sub (gethash connection (drover-remote--state-subs state))))
        (drover-remote--flush sub)
        (let ((snap (cdar sent)))
          (should (equal (plist-get snap :t) "snap"))
          (should (eq (plist-get snap :first) t))
          (should (eq (plist-get snap :last) t))
          (should (= (length (plist-get snap :recs)) 2))
          (should (= (plist-get snap :to) 2)))
        ;; A change, coalesced while the snapshot is not acknowledged.
        (setf (drover-session-title (car drover-test-sessions)) "A1")
        (drover-backend-changed 'fake "a") (drover-changed-now)
        (setq drover-test-sessions (cdr drover-test-sessions))
        (setcar drover-test-sessions (drover-copy-record (car drover-test-sessions)))
        (setf (drover-session-title (car drover-test-sessions)) "B1")
        (drover-backend-changed 'fake "a") (drover-backend-changed 'fake "b") (drover-changed-now)
        (should (= (length sent) 1))
        (drover-remote--acked state connection (list :n 1))
        (let ((up (cdar sent)))
          (should (equal (plist-get up :t) "up"))
          (should (= (plist-get up :from) 2))
          (should (equal (append (plist-get up :gone) nil) '(["fake" "a"])))
          (should (equal (mapcar (lambda (r) (plist-get r :title)) (plist-get up :recs)) '("B1")))
          (should (= (plist-get up :to) (drover-remote--state-rev state))))
        (should (= (hash-table-count (drover-remote--state-tombs state)) 1))
        ;; Coming back at revision 2: the changes since, not a snapshot.
        (setq sent nil)
        (drover-remote--subscribe state 'c2 peer (list :epoch "e1" :rev 2))
        (should-not (gethash connection (drover-remote--state-subs state)))
        (drover-remote--flush (gethash 'c2 (drover-remote--state-subs state)))
        (let ((up (cdar sent)))
          (should (equal (plist-get up :t) "up"))
          (should (= (plist-get up :from) 2))
          (should (= (length (plist-get up :recs)) 1))
          (should (= (length (plist-get up :gone)) 1)))
        ;; Another epoch, or a revision before the tombstones: a snapshot.
        (setq sent nil)
        (drover-remote--subscribe state 'c3 peer (list :epoch "e0" :rev 2))
        (drover-remote--flush (gethash 'c3 (drover-remote--state-subs state)))
        (should (equal (plist-get (cdar sent) :t) "snap"))
        (setq sent nil)
        (setf (drover-remote--state-floor state) 3)
        (drover-remote--subscribe state 'c4 peer (list :epoch "e1" :rev 2))
        (drover-remote--flush (gethash 'c4 (drover-remote--state-subs state)))
        (should (equal (plist-get (cdar sent) :t) "snap"))))))

(defun drover-remote-test--take (table messages)
  "Hold in TABLE the records of MESSAGES, snapshots compared, oldest first.
Return the identifiers of the sessions they carried, sorted."
  (let ((ids nil))
    (dolist (message messages)
      (seq-doseq (data (plist-get message :recs))
        (should (plist-get data :h))
        (push (aref (plist-get data :k) 1) ids)
        (drover-remote--hold table data))
      (drover-remote--hold-groups table message))
    (sort ids #'string<)))

(ert-deftest drover-remote-test-compares-groups ()
  "A peer telling digests of what it holds is sent the groups that differ, whole."
  (drover-remote-test-owning (mapcar (lambda (number) (drover-test-session (format "s%03d" number)))
                                     (number-sequence 1 300))
    (let ((peer (drover-remote-test--peer state "core"))
          (drover-remote-batch 50)
          (drover-remote-window 1000)
          (table (drover-remote--held-table "core" "live"))
          (serial 0))
      (cl-labels ((held () (sort (mapcar (lambda (text) (string-remove-prefix "fake " text))
                                         (hash-table-keys table))
                                 #'string<))
                  (served () (sort (mapcar #'drover-session-id drover-test-sessions) #'string<))
                  (group (id count) (drover-remote--group (drover-remote--place (concat "fake " id)) count))
                  (subscribe (&optional count sums)
                    (let ((connection (intern (format "c%d" (cl-incf serial))))
                          (count (or count (drover-remote--held-count "core" '("live")))))
                      (setq sent nil)
                      (drover-remote--subscribe
                       state connection peer
                       (list :epoch "e0" :rev 1 :groups count
                             :sums (or sums (drover-remote--held-sums "core" "live" count))))
                      (let ((sub (gethash connection (drover-remote--state-subs state))))
                        (while (drover-remote--sub-kind sub) (drover-remote--flush sub)))
                      (nreverse (mapcar #'cdr sent))))
                  (change (id function)
                    (let ((copy (drover-copy-record (seq-find (lambda (session) (equal (drover-session-id session) id))
                                                              drover-test-sessions))))
                      (funcall function copy)
                      (setq drover-test-sessions
                            (cons copy (seq-remove (lambda (session) (equal (drover-session-id session) id))
                                                   drover-test-sessions)))
                      (drover-backend-changed 'fake id)
                      (drover-changed-now))))
        ;; Nothing held: all of them, each group whole in one message.
        (let ((messages (subscribe)))
          (should (length> messages 5))
          (should (seq-every-p (lambda (message) (length< (plist-get message :recs) 51)) messages))
          (should (eq (plist-get (car messages) :first) t))
          (should (equal (mapcar (lambda (message) (plist-get message :last)) (last messages 2)) '(:false t)))
          (let ((groups (mapcan (lambda (message) (append (plist-get message :groups) nil)) messages)))
            (should (equal groups (seq-uniq groups))))
          (dolist (message messages)
            (seq-doseq (data (plist-get message :recs))
              (should (seq-contains-p (plist-get message :groups)
                                      (group (aref (plist-get data :k) 1) (plist-get message :of))))))
          (should (equal (drover-remote-test--take table messages) (served))))
        ;; The same held: one message, no session.
        (let ((messages (subscribe)))
          (should (length= messages 1))
          (should (equal (plist-get (car messages) :recs) []))
          (should (equal (plist-get (car messages) :groups) []))
          (should (eq (plist-get (car messages) :last) t)))
        ;; Its display in other faces: the same session.
        (change "s007" (lambda (session)
                         (setf (drover-session-agent-display session) (propertize "Build" 'face 'bold))))
        (drover-remote-test--take table (subscribe))
        (change "s007" (lambda (session)
                         (setf (drover-session-agent-display session) (propertize "Build" 'face 'italic))))
        (should-not (drover-remote-test--take table (subscribe)))
        ;; One changed, one gone, one new: the sessions of their groups.
        (let* ((count (drover-remote--held-count "core" '("live")))
               (groups (mapcar (lambda (id) (group id count)) '("s010" "s020" "new"))))
          (change "s010" (lambda (session) (setf (drover-session-title session) "Changed")))
          (setq drover-test-sessions
                (cons (drover-test-session "new")
                      (seq-remove (lambda (session) (equal (drover-session-id session) "s020")) drover-test-sessions)))
          (drover-backend-changed 'fake "s020") (drover-backend-changed 'fake "new") (drover-changed-now)
          (should (equal (drover-remote-test--take table (subscribe count))
                         (seq-filter (lambda (id) (memql (group id count) groups)) (served))))
          (should (equal (held) (served)))
          (should-not (drover-remote-test--take table (subscribe))))
        ;; Digests that are none: all of them.  No number of groups: a snapshot as before.
        (should (equal (drover-remote-test--take table (subscribe 64 "abc")) (served)))
        (dolist (count (list 0 -1 "64" (1+ drover-remote--group-limit)))
          (let ((messages (subscribe count "")))
            (should-not (plist-member (car messages) :groups))
            (should (length= (served) (apply #'+ (mapcar (lambda (message) (length (plist-get message :recs)))
                                                         messages))))
            (should-not (plist-member (aref (plist-get (car messages) :recs) 0) :h))))))))

(ert-deftest drover-remote-test-fetches-differences ()
  "Archived sessions fetched again come as they are held, but those that changed."
  (drover-remote-test-owning nil
    (let* ((peer (drover-remote-test--peer state "core"))
           (archive (mapcar (lambda (number)
                              (drover-test-session (format "s%d" number) :archived 1000.0))
                            (number-sequence 1 30)))
           (fetched nil)
           (carried nil))
      (setf (drover-remote--peer-backend peer) 'remote:core
            (drover-remote--peer-ops peer) (make-hash-table :test #'equal))
      (drover-register-backend 'fake :sessions #'ignore :archived (lambda (callback) (funcall callback archive)))
      (cl-letf (((symbol-function 'drover-remote--request)
                 (lambda (peer message callback &rest _)
                   (setq sent nil carried nil)
                   (should (equal (plist-get message :op) "fetch"))
                   (drover-remote--serve-fetch 'c1 "archived" (plist-get message :gen)
                                               (plist-get message :groups) (plist-get message :held))
                   (funcall callback (list :ok t :sources (vconcat (drover-remote--fetch-sources "archived"))) nil)
                   (dolist (entry (reverse sent))
                     (seq-doseq (data (plist-get (cdr entry) :recs))
                       (push (aref (plist-get data :k) 1) carried))
                     (drover-remote--fetched peer (cdr entry))))))
        (cl-flet ((fetch ()
                    (drover-remote--fetch peer "archived" (lambda (sessions) (setq fetched sessions)))
                    (sort (mapcar (lambda (session) (cdr (drover-session-id session))) fetched) #'string<))
                  (kept () (sort (mapcar #'drover-session-id archive) #'string<)))
          (should (equal (fetch) (kept)))
          (should (length= carried 30))
          (should (seq-every-p #'drover-session-archived fetched))
          ;; Nothing changed: the same records, none carried.
          (let ((before fetched))
            (should (equal (fetch) (kept)))
            (should-not carried)
            (should (seq-every-p (lambda (record) (memq record before)) fetched)))
          ;; One gone, one renamed: few carried, both told.
          (setq archive (cons (drover-test-session "s2" :archived 1000.0 :title "Renamed") (nthcdr 2 archive)))
          (should (equal (fetch) (kept)))
          (should (member "s2" carried))
          (should (length< carried 6))
          (should (equal (drover-session-title (seq-find (lambda (session)
                                                           (equal (drover-session-id session) '(fake . "s2")))
                                                         fetched))
                         "Renamed"))
          ;; Decoded anew from what is held, as after a restart.
          (clrhash (drover-remote--peer-rows peer))
          (should (equal (fetch) (kept)))
          (should-not carried)
          (should (seq-every-p #'drover-session-archived fetched))
          ;; A backend gone from its host is held no more.
          (should (member "archived/fake" (drover-remote--held-lists "core" "archived")))
          (drover-unregister-backend 'fake)
          (should-not (fetch))
          (should-not (member "archived/fake" (drover-remote--held-lists "core" "archived"))))))))

(ert-deftest drover-remote-test-tombstones-bounded ()
  "Tombstones are kept for the last sessions gone only, the floor rising past them."
  (drover-remote-test-owning nil
    (let ((drover-remote-tombstones 3))
      (dotimes (i 5) (drover-remote--tomb state (cons 'fake (format "%d" i)) (1+ i)))
      (should (= (drover-remote--state-tomb-count state) 3))
      (should (= (hash-table-count (drover-remote--state-tombs state)) 3))
      (should (= (drover-remote--state-floor state) 2)))))

(ert-deftest drover-remote-test-lag-coalesces ()
  "A peer not acknowledging gets one update of a session changed many times."
  (drover-remote-test-owning (list (drover-test-session "a"))
    (let ((peer (drover-remote-test--peer state "core")))
      (drover-remote--subscribe state 'c1 peer nil)
      (let ((sub (gethash 'c1 (drover-remote--state-subs state))))
        (drover-remote--flush sub)
        (dotimes (i 500)
          (setf (car drover-test-sessions) (drover-copy-record (car drover-test-sessions)))
          (setf (drover-session-title (car drover-test-sessions)) (format "T%d" i))
          (drover-backend-changed 'fake "a")
          (drover-changed-now)
          (drover-remote--flush sub))
        (should (= (length sent) 1))
        (should (= (hash-table-count (drover-remote--sub-dirty sub)) 1))
        (drover-remote--acked state 'c1 (list :n 1))
        (should (= (length sent) 2))
        (should (equal (plist-get (aref (plist-get (cdar sent) :recs) 0) :title) "T499"))))))

(ert-deftest drover-remote-test-serves-its-own-only ()
  "A host serves its own backends' sessions: never those of a peer, a conversation once."
  (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "x"))
    (drover-test-register-simple 'remote:core
                                 (list (drover-session-create :backend 'remote:core :id '(fake . "z")
                                                              :host "core" :title "theirs"))
                                 :remote "core")
    (drover-test-register-simple 'other
                                 (list (drover-test-session "b" :backend 'other
                                                            :engine 'fake :engine-id "x")))
    (setq drover--index nil)
    (drover-index)
    (drover-remote--sync-all state)
    (should (equal (hash-table-keys (drover-remote--state-sent state)) '((fake . "a"))))))

;;;; Choosing a connection

(ert-deftest drover-remote-test-election ()
  "Of two connections of one Emacs, the one dialed by the host sorting first is kept."
  (skip-unless (drover-remote-test--available-p))
  (let ((used nil) (closed nil) (refused nil))
    (cl-letf (((symbol-function 'spyglass-connection-live-p) (lambda (c) (not (memq c closed))))
              ((symbol-function 'spyglass-disconnect) (lambda (c) (push c closed)))
              ((symbol-function 'drover-remote--use)
               (lambda (_state peer connection) (setf (drover-remote--peer-connection peer) connection)
                 (push connection used)))
              ((symbol-function 'drover-remote--refuse) (lambda (c why &rest _) (push (cons c why) refused))))
      (dolist (case '(("reaver" "core" ours theirs) ("core" "reaver" theirs ours)))
        (pcase-let ((`(,me ,them ,first ,second) case))
          (let* ((drover-host me)
                 (state (drover-remote--state-make))
                 (peer (drover-remote-test--peer state them)))
            (setq used nil closed nil refused nil)
            (setf (drover-remote--peer-dialed peer) 'ours
                  (drover-remote--peer-candidates peer)
                  (list (cons first (list :inst "i1" :ours (eq first 'ours) :time 1.0))))
            (drover-remote--elect state peer)
            (should (eq (drover-remote--peer-connection peer) first))
            (push (cons second (list :inst "i1" :ours (eq second 'ours) :time 2.0))
                  (drover-remote--peer-candidates peer))
            (drover-remote--elect state peer)
            ;; core sorts first: the connection core dialed is kept.
            (let ((kept (if (string< me them) 'ours 'theirs)))
              (should (eq (drover-remote--peer-connection peer) kept))
              (should (equal closed (if (eq kept 'ours) nil '(ours)))))
            ;; Another Emacs of the same host is refused while one is kept.
            (push (cons 'other (list :inst "i2" :ours nil :time 3.0)) (drover-remote--peer-candidates peer))
            (drover-remote--elect state peer)
            (should (assq 'other refused))
            (should-not (eq (drover-remote--peer-connection peer) 'other))))))))

(ert-deftest drover-remote-test-reach ()
  "How a peer is reached, defaults filled in; a dialer reached otherwise now closes.
As when its program changed from myssh to ssh, or the default program did."
  (skip-unless (drover-remote-test--available-p))
  (let ((closed nil)
        (drover-remote-ssh-program "ssh")
        (spyglass-remote-registration-file "~/.emacs.d/spyglass/server.json"))
    (cl-letf (((symbol-function 'spyglass-disconnect) (lambda (c) (push c closed))))
      (let ((peer (drover-remote--peer-make :name "core" :properties '(:dial t :program "myssh"))))
        (should (equal (drover-remote--reach peer)
                       '(:ssh "core" :program "myssh" :file "~/.emacs.d/spyglass/server.json" :args nil)))
        (setf (drover-remote--peer-reach peer) (drover-remote--reach peer)
              (drover-remote--peer-dialed peer) 'old)
        (should-not (drover-remote--redial-if-moved peer))
        (should (eq (drover-remote--peer-dialed peer) 'old))
        (setf (drover-remote--peer-properties peer) '(:dial t))
        (should (drover-remote--redial-if-moved peer))
        (should-not (drover-remote--peer-dialed peer))
        (should (equal closed '(old)))
        (setf (drover-remote--peer-reach peer) (drover-remote--reach peer)
              (drover-remote--peer-dialed peer) 'next)
        (let ((drover-remote-ssh-program "ssh2"))
          (should (drover-remote--redial-if-moved peer)))
        (should (equal closed '(next old)))
        (should (string-match-p "reached otherwise" (nth 2 (car (drover-remote--peer-history peer))))))
      (should (equal (drover-remote--reach (drover-remote--peer-make :name "here"
                                                                     :properties '(:dial t :local "reg.json")))
                     (list :local (expand-file-name "reg.json")))))))

;;;; Two Emacs

(ert-deftest drover-remote-test-registered-anew ()
  "Its file loaded anew, as reloading drover does, the peers' backends take its properties.
Their sessions stay, as received."
  (drover-remote-test-with nil
    (let ((registration (drover-remote-test-start-agent dir)))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 3)
      (drover-remote-test-synced 3)
      (let ((sessions (drover-backend-property 'remote:agent :sessions)))
        ;; As an older drover registered it.
        (drover-register-backend 'remote:agent :label "agent" :remote "agent" :sessions sessions)
        (should-not (drover-backend-property 'remote:agent :recap))
        (load "drover-remote" nil t)
        (should (drover-backend-property 'remote:agent :recap))
        (should (drover-backend-property 'remote:agent :reports-changes))
        (drover-remote-test-synced 3)))))

(ert-deftest drover-remote-test-viewer-peer ()
  "A viewer, as a phone, is never subscribed to, nor listed, its link its own.
The agent takes this host for a viewer: it serves its sessions as to
any peer, never subscribes to this host's, lists it in no group,
column nor filter, and keeps the connection with its heartbeats and
resume window."
  (drover-remote-test-with (list (drover-test-session "mine"))
    (let ((registration (let ((process-environment (cons "DROVER_AGENT_VIEWERS=viewer" process-environment)))
                          (drover-remote-test-start-agent dir))))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 3)
      (drover-remote-test-synced 3)
      (drover-remote-test-settle 0.3)
      (should (= (plist-get (drover-remote-owner-stats) :subscribers) 0))
      (should (equal (append (plist-get (drover-remote-test-command "host-names") :names) nil) nil))
      (let ((link (drover-remote-test-command "peer-link" :peer "viewer")))
        (should (eq (plist-get link :viewer) t))
        (should (= (plist-get link :interval) 2.0))
        (should (= (plist-get link :timeout) 8.0))
        (should (= (plist-get link :resume) 30.0))
        (should (string-prefix-p "viewer, connected" (plist-get link :line))))
      ;; Its stream ending, nothing of it is dimmed there: it is waited for.
      (spyglass-connection-drop-stream (drover-remote-test--agent-connection))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
      (should (equal (plist-get (plist-get (drover-remote-test-command "stats" :peer "viewer") :peer) :state)
                     "open"))
      (should (= (plist-get (drover-remote-owner-stats) :subscribers) 0)))))

(defun drover-remote-test--pushes (count)
  "Wait until the agent posted COUNT pushes; return them, oldest first.
Fewer fail the test, rather than leave its checks to the pushes before."
  (let (pushes)
    (drover-remote-test-wait
     (lambda ()
       (setq pushes (plist-get (drover-remote-test-command "pushes") :pushes))
       (>= (length pushes) count))
     10)
    (should (>= (length pushes) count))
    (append pushes nil)))

(defun drover-remote-test--opened (push key)
  "Return PUSH, [URL TOKEN BODY] posted by the agent, opened with KEY, a plist."
  (json-parse-string (drover-remote-push-open key "kid1" (aref push 2) "agent")
                     :object-type 'plist :array-type 'list :false-object nil :null-object nil))

(ert-deftest drover-remote-test-push ()
  "A phone registers with its host, which pushes it what needs the user.
Sealed with the phone's key, held while the user types there, nothing
pushed while the phone is in front, and the registration surviving a
restart of the host's remote layer, its counters rising."
  (drover-remote-test-with nil
    (require 'drover-remote-push)
    (skip-unless (drover-remote-push-available-p))
    (let* ((registration (let ((process-environment (append '("DROVER_AGENT_VIEWERS=viewer"
                                                              "DROVER_AGENT_PUSH=record")
                                                            process-environment)))
                           (drover-remote-test-start-agent dir)))
           (key (apply #'unibyte-string (number-sequence 1 32)))
           (set (list :url "https://ntfy.example/upTopic?up=1" :key (base64url-encode-string key t)
                      :kid "kid1" :detail "full")))
      (drover-remote-test-connect registration)
      (should (member "push" (drover-remote--peer-caps (drover-remote--peer "agent"))))
      (drover-remote-test-command "sessions" :n 3)
      (drover-remote-test-synced 3)
      ;; Only the sessions notifying the user are pushed.
      (drover-remote-test-command "notify" :ids ["s0" "s1" "s2"])
      (pcase-let ((`(,reply ,error) (drover-remote--wait (drover-remote--peer "agent") (list :op "push" :set set) 10)))
        (should-not error)
        (should (eq (plist-get reply :ok) t)))
      ;; s2 is done: pushed.
      (let* ((pushes (drover-remote-test--pushes 1))
             (push (drover-remote-test--opened (car (last pushes)) key)))
        (should (equal (aref (car pushes) 0) "https://ntfy.example/upTopic?up=1"))
        (should (equal (plist-get push :h) "agent"))
        (should (equal (mapcar (lambda (e) (plist-get e :k)) (plist-get push :e)) '(("fake" "s2")))))
      ;; Waiting on a permission: its request, choices and all.
      (drover-remote-test-command "ask" :ids ["s0"])
      (let* ((pushes (drover-remote-test--pushes 2))
             (push (drover-remote-test--opened (car (last pushes)) key))
             (first (car (plist-get push :e))))
        (should (equal (plist-get push :r) "need"))
        (should (equal (plist-get first :k) '("fake" "s0")))
        (should (equal (plist-get (plist-get first :q) :id) "perm-s0"))
        (should (equal (plist-get (plist-get first :q) :ch) '("once" "always" "reject"))))
      ;; In front: nothing pushed; leaving, nothing either.
      (drover-remote--send (drover-remote-test--agent-connection) (list :t "fg" :on t))
      (drover-remote-test-command "change" :ids ["s1"] :status "failed" :now t)
      (drover-remote-test-settle 0.5)
      (drover-remote--send (drover-remote-test--agent-connection) (list :t "fg" :on :false))
      (drover-remote-test-settle 0.5)
      (should (= (length (plist-get (drover-remote-test-command "pushes") :pushes)) 2))
      ;; Typing there: what is new waits for the user to stop.
      (drover-remote-test-command "idle" :seconds 3)
      (drover-remote-test-command "change" :ids ["s1"] :status "done" :now t)
      (drover-remote-test-settle 0.5)
      (should (= (length (plist-get (drover-remote-test-command "pushes") :pushes)) 2))
      (drover-remote-test-command "idle" :seconds 500)
      (drover-remote-test-command "fire-idle")
      (let ((push (drover-remote-test--opened (car (last (drover-remote-test--pushes 3))) key)))
        (should (equal (plist-get (seq-find (lambda (e) (equal (plist-get e :k) '("fake" "s1")))
                                            (plist-get push :e))
                                  :st)
                       "done")))
      ;; A restart of its remote layer keeps the phone, its counters rising.
      (drover-remote-test-command "restart")
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
      (drover-remote-test-settle 0.5)
      (drover-remote-test-command "change" :ids ["s1"] :status "idle" :now t)
      (let* ((pushes (drover-remote-test--pushes 4))
             (seqs (mapcar (lambda (push) (plist-get (drover-remote-test--opened push key) :s)) pushes)))
        (should (equal seqs (sort (copy-sequence seqs) #'<)))
        (should (= (length (seq-uniq seqs)) (length seqs)))))))

(ert-deftest drover-remote-test-budgets ()
  "A peer's budget shows here as its owner tells it, and only its owner tells the user.
The agent owns a budget: it tells its desktop once as the budget passes
each threshold, and its phone in the push's `b'.  This host follows
the budget, its numbers and the thresholds told, and tells nothing."
  (drover-remote-test-with nil
    (require 'drover-budget)
    (require 'drover-remote-push)
    (skip-unless (drover-remote-push-available-p))
    (let* ((told nil)
           (drover-budget-sources nil)
           (drover-budget--budgets (make-hash-table :test #'equal))
           (drover-budget--peers (make-hash-table :test #'equal))
           (drover-budget--unheard (make-hash-table :test #'equal))
           (drover-budget--loaded t)
           (drover-budget-fetch-function (lambda (_url callback) (funcall callback "no source here")))
           (drover-notify-function (lambda (notification) (push notification told) nil))
           (registration (with-environment-variables (("DROVER_AGENT_VIEWERS" "viewer")
                                                      ("DROVER_AGENT_PUSH" "record"))
                           (drover-remote-test-start-agent dir)))
           (key (apply #'unibyte-string (number-sequence 1 32))))
      (unwind-protect
          (progn
            (drover-budget-mode 1)
            (cancel-timer drover-budget--timer)
            (drover-remote-test-connect registration)
            (should (member "budgets" (drover-remote--peer-caps (drover-remote--peer "agent"))))
            (pcase-let ((`(,reply ,error)
                         (drover-remote--wait (drover-remote--peer "agent")
                                              (list :op "push" :set (list :url "https://ntfy.example/upTopic?up=1"
                                                                          :key (base64url-encode-string key t)
                                                                          :kid "kid1" :detail "full"))
                                              10)))
              (should-not error)
              (should (eq (plist-get reply :ok) t)))
            ;; 82%: the agent tells it once; this host shows it.
            (let ((there (append (plist-get (drover-remote-test-command "budget" :spend 4100) :told) nil)))
              (should (length= there 1))
              (should (string-prefix-p "82% of the cap: $4,100.00 of $5,000" (car there))))
            (drover-remote-test-wait (lambda () (gethash "agent" drover-budget--peers)))
            (pcase-let ((`(,source . ,entry) (car (gethash "agent" drover-budget--peers))))
              (should (equal (plist-get source :host) "agent"))
              (should (equal (plist-get source :label) "Gateway"))
              (should (= (plist-get entry :spend) 4100))
              (should (equal (plist-get entry :told) '(80))))
            (should (equal (plist-get (global-status-entry 'drover-budget) :value) "$4,100/$5,000"))
            (should (eq (plist-get (global-status-entry 'drover-budget) :state) 'waiting))
            ;; Its phone is pushed the budget, apart from the sessions.
            (let ((push (drover-remote-test--opened (car (last (drover-remote-test--pushes 1))) key)))
              (should (equal (plist-get push :r) "need"))
              (should (= (plist-get push :n) 0))
              (should (equal (mapcar (lambda (b) (list (plist-get b :n) (plist-get b :th) (plist-get b :sp)))
                                     (plist-get push :b))
                             '(("gateway" 80 4100)))))
            ;; Read again the same: told nothing more, there or here.
            (should (length= (plist-get (drover-remote-test-command "budget" :spend 4100) :told) 1))
            ;; Over the cap: told once more there, followed here.
            (should (length= (plist-get (drover-remote-test-command "budget" :spend 5002) :told) 2))
            (drover-remote-test-wait
             (lambda () (equal (plist-get (cdar (gethash "agent" drover-budget--peers)) :told) '(80 95 100))))
            (should (string-prefix-p "over until " (plist-get (global-status-entry 'drover-budget) :value)))
            (should (eq (plist-get (global-status-entry 'drover-budget) :state) 'alert))
            (let ((push (drover-remote-test--opened (car (last (drover-remote-test--pushes 2))) key)))
              (should (equal (mapcar (lambda (b) (plist-get b :th)) (plist-get push :b)) '(100))))
            ;; This host told nothing of the agent's budget.
            (should-not told))
        (drover-budget-mode -1)))))

(ert-deftest drover-remote-test-options-args ()
  "Options an action carries are checked and bounded, hostile ones refused."
  (should (equal (drover-remote--check-args "options" '(:agent "plan" :model ["anthropic" "opus"] :variant "high"))
                 '(:agent "plan" :model ("anthropic" . "opus") :variant high)))
  (should (equal (drover-remote--check-args "options" '(:model [:false "m1"]))
                 '(:agent nil :model (nil . "m1") :variant nil)))
  (should (equal (drover-remote--check-args "send" '(:text "go" :agent "build"))
                 '(:text "go" :agent "build" :model nil :variant nil)))
  ;; What to do with the requests the session waits on.
  (should (equal (drover-remote--check-args "send" '(:text "go" :pending "dismiss"))
                 '(:text "go" :pending dismiss :agent nil :model nil :variant nil)))
  (should (equal (drover-remote--check-args "send" '(:text "go" :pending "queue"))
                 '(:text "go" :pending queue :agent nil :model nil :variant nil)))
  (should (stringp (drover-remote--check-args "send" '(:text "go" :pending "ignore"))))
  (should (stringp (drover-remote--check-args "send" '(:text "go" :pending 3))))
  (dolist (bad (list nil '(:agent :false) '(:model "opus") '(:model ["a"]) '(:model [1 2])
                     '(:variant "Not A Symbol") (list :agent (make-string 500000 ?a) :variant 3)))
    (ert-info ((format "%S" (seq-take bad 2)))
      (should (stringp (drover-remote--check-args "options" bad)))))
  (should (stringp (drover-remote--check-args "send" '(:text "go" :model "x")))))

(ert-deftest drover-remote-test-settable-travels ()
  "Records tell which options their owner can change; the peer notes them beside the record."
  (drover-test-with-backend (list (drover-test-session "a" :engine 'fake)
                                  (drover-test-session "b" :engine 'fake))
    (setq drover-test-settable '(("a" :model)))
    (should (equal (plist-get (drover-remote-encode-record '(fake . "a") (drover-test-session "a" :engine 'fake)) :set)
                   ["model"]))
    (should (equal (plist-get (drover-remote-encode-record '(fake . "b") (drover-test-session "b" :engine 'fake)) :set)
                   ["agent" "model" "variant"]))
    ;; A backend applying no options tells none.
    (setf (plist-get (alist-get 'fake drover--backends) :apply-options) nil)
    (should-not (plist-member (drover-remote-encode-record '(fake . "a") (drover-test-session "a" :engine 'fake))
                              :set)))
  (let ((peer (drover-remote--peer-make :ops (make-hash-table :test #'equal)
                                        :settable (make-hash-table :test #'equal)))
        (key '(fake . "a")))
    (drover-remote--note-ops peer key '(:ops ["send" "options"] :set ["model"]))
    (should (equal (gethash key (drover-remote--peer-settable peer)) '(:model)))
    ;; Hostile names are dropped, duplicates told once.
    (drover-remote--note-ops peer key (list :ops ["options"] :set (vector "agent" "rm -rf" 3 "agent" :false)))
    (should (equal (gethash key (drover-remote--peer-settable peer)) '(:agent)))
    (drover-remote--note-ops peer key '(:ops ["options"] :set []))
    (should (equal (gethash key (drover-remote--peer-settable peer) 'untold) nil))
    ;; An older drover tells nothing: nothing is noted.
    (drover-remote--note-ops peer key '(:ops ["options"]))
    (should (eq (gethash key (drover-remote--peer-settable peer) 'untold) 'untold))
    (drover-remote--note-ops peer key '(:ops ["options"] :set ["variant"]))
    (drover-remote--forget-ops peer key)
    (should (eq (gethash key (drover-remote--peer-settable peer) 'untold) 'untold))
    (should (eq (gethash key (drover-remote--peer-ops peer) 'untold) 'untold))))

(ert-deftest drover-remote-test-options-performed ()
  "Options are applied through the backend, an incompatible model refused."
  (drover-test-with-engines
   (drover-test-register-engine 'fake)
   (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :status 'idle))
     (let ((record (drover-index-session '(fake . "a")))
           (outcomes nil))
       (should (member "options" (append (drover-remote--record-ops record) nil)))
       (drover-remote--tell-model 'fake (drover-test-model "m1" :provider-id "p" :name "M1"))
       (drover-remote--perform "options" '(:agent "plan" :model ("p" . "m1") :variant high) record
                               (lambda (ok &optional message) (push (list ok message) outcomes)))
       (should (equal (car outcomes) '(t nil)))
       (let ((applied (seq-find (lambda (call) (eq (car call) :apply-options)) drover-test-calls)))
         (should (equal (plist-get (nth 2 applied) :agent) "plan"))
         (should (equal (drover-model-id (plist-get (nth 2 applied) :model)) "m1"))
         (should (eq (plist-get (nth 2 applied) :variant) 'high)))
       (setq drover-test-calls nil)
       (drover-remote--perform "options" '(:model ("q" . "elsewhere") :variant low) record
                               (lambda (ok &optional message _waits _data fact) (push (list ok message fact) outcomes)))
       (should-not (car (car outcomes)))
       (should (string-match-p "no matching model" (cadr (car outcomes))))
       (should (equal (nth 2 (car outcomes)) "refused"))
       ;; Not refused but lost, they may apply later: told by the failure, or by the time it took.
       (should (equal (drover-remote--options-fact (propertize "No answer" 'drover-failure 'lost) (float-time)) "unsent"))
       (should (equal (drover-remote--options-fact "No answer" (- (float-time) drover-step-timeout)) "unsent"))
       (let ((applied (seq-find (lambda (call) (eq (car call) :apply-options)) drover-test-calls)))
         (should-not (plist-get (nth 2 applied) :model))
         (should-not (plist-get (nth 2 applied) :variant)))))))

(ert-deftest drover-remote-test-options-of-the-last-turn ()
  "The backend's word that a model applies is enough, though the last turn ran another."
  (drover-test-with-engines
    (drover-test-register-engine 'fake)
    (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :status 'idle))
      (setf (alist-get 'fake drover--backends)
            (append (list :options (lambda (_session)
                                     (list :model (drover-test-model "m0" :provider-id "p" :name "M0"))))
                    (alist-get 'fake drover--backends)))
      (drover-remote--tell-model 'fake (drover-test-model "m1" :provider-id "p" :name "M1"))
      (let ((outcome nil))
        (drover-remote--perform "options" '(:model ("p" . "m1")) (drover-index-session '(fake . "a"))
                                (lambda (ok &optional message) (setq outcome (list ok message))))
        (should (equal outcome '(t nil)))))))

(ert-deftest drover-remote-test-send-options-refused ()
  "A prompt whose options do not apply is not sent, and its sender told why."
  (drover-test-with-engines
    (drover-test-register-engine 'fake)
    (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :status 'idle))
      (let ((record (drover-index-session '(fake . "a")))
            (refusal "It offers no M1 for a running session")
            (sent nil)
            (outcome nil))
        (setf (alist-get 'fake drover--backends)
              (append (list :submit (lambda (_session text then &rest _) (push text sent) (funcall then))
                            :apply-options (lambda (_session _options then &optional else)
                                             (if refusal (funcall else refusal) (funcall then))))
                      (alist-get 'fake drover--backends)))
        (cl-flet ((send ()
                    (setq outcome nil)
                    (drover-remote--perform "send" '(:text "Go on" :agent "plan") record
                                            (lambda (ok &optional message &rest _) (setq outcome (list ok message))))
                    outcome))
          (should (equal (send) (list nil refusal)))
          (should-not sent)
          (setq refusal nil)
          (should (equal (send) '(t nil)))
          (should (equal sent '("Go on"))))))))

(ert-deftest drover-remote-test-send-failed ()
  "A peer's prompt whose sending failed goes on from the queue here, unless refused or nothing can tell.
What the failure is sure of is told, by which the peer's queue decides."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :directory #'ignore)
    (drover-test-with-state
      (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "conv-a" :status 'idle)
                                       (drover-test-session "new" :engine 'fake :status 'idle))
        (let ((drover-schedule--queue nil)
              (failure nil)
              (submitted nil)
              (outcome nil))
          (drover-remote-test--peer state "laptop")
          (setf (alist-get 'fake drover--backends)
                (append (list :submit (lambda (_session text _then else &rest _)
                                        (push text submitted)
                                        (apply else failure)))
                        (alist-get 'fake drover--backends)))
          (unwind-protect
              (cl-flet* ((send (id &optional still)
                           (setq outcome nil)
                           (let ((drover-remote--acting-peer "laptop")
                                 (drover-remote--acting-still (or still #'always)))
                             (drover-remote--perform "send" (list :text "Go on" :run "run-1")
                                                     (drover-index-session (cons 'fake id))
                                                     (lambda (ok &optional message _waits _data fact)
                                                       (setq outcome (list ok message fact)))))
                           outcome)
                         (queued () (prog1 (car (drover-schedule--jobs))
                                      (mapc #'drover-schedule-cancel (copy-sequence (drover-schedule--jobs)))
                                      (mapc (lambda (job) (drover-schedule-forget (plist-get job :id)))
                                            (copy-sequence (drover-schedule--jobs))))))
                (require 'drover-schedule)
                ;; Refused: told, not queued.
                (setq failure '("No such agent" refused))
                (should (equal (send "a") '(nil "No such agent" "refused")))
                (should (equal (get-text-property 0 'drover-run (car submitted)) "run-1"))
                (should-not (queued))
                ;; Not sent: queued, as the run the peer named, to go again.
                (setq failure '("The service is away" t))
                (should (equal (send "a") '(queued "it did not go (The service is away): it goes again once it can" nil)))
                (let ((job (queued)))
                  (should (equal (plist-get job :run) "run-1"))
                  (should (equal (plist-get job :prompt) "Go on"))
                  (should-not (plist-get job :uncertain)))
                ;; It may have gone, and nothing reads its conversation: the peer is told, who decides.
                (setq failure '("Connection lost"))
                (should (equal (send "a") '(nil "Connection lost" nil)))
                (should-not (queued))
                ;; Read by its engine: queued, to be looked for first.
                (drover-test-register-engine 'fake :directory #'ignore :received #'ignore)
                (should (equal (send "a") '(queued "it may have gone (Connection lost): it goes again unless its conversation got it"
                                                   nil)))
                (let ((job (queued)))
                  (should (equal (plist-get job :run) "run-1"))
                  (should (numberp (plist-get job :uncertain)))
                  (should (<= (plist-get job :run-at) (plist-get job :uncertain))))
                ;; Past its deadline, the peer was told already, and goes on itself.
                (should (equal (send "a" #'ignore) '(nil "Connection lost" nil)))
                (should-not (queued))
                ;; A session whose conversation is not known yet cannot be queued for.
                (setq failure '("The service is away" t))
                (should (equal (send "new") '(nil "The service is away" "unsent")))
                (should-not (queued)))
            (when drover-schedule--queue
              (mapc #'cancel-timer (hash-table-values (drover-schedule--timers))))))))))

(ert-deftest drover-remote-test-failure-told ()
  "What came of an action that failed tells whether it may have been done all the same."
  (drover-remote-test-owning nil
    (let* ((peer (drover-remote-test--peer state "laptop"))
           (session (drover-session-create :id '(fake . "a") :title "A" :backend 'remote:laptop))
           (live t)
           (asked nil)
           (told nil))
      (setf (drover-remote--state-epoch state) "e1234567")
      (cl-letf (((symbol-function 'spyglass-connection-live-p) (lambda (_) live))
                ((symbol-function 'spyglass-channel-request)
                 (lambda (_connection _channel message callback &optional _timeout)
                   (push (cons message callback) asked)))
                ((symbol-function 'drover-remote--refusal) #'ignore)
                ((symbol-function 'drover-remote--note-failures) #'ignore))
        (cl-flet ((submit (answer &optional again)
                    (setq live t asked nil told nil)
                    (setf (drover-remote--peer-connection peer) 'connection)
                    (drover-remote--submit "laptop" session (propertize "Go on" 'drover-run "run-1")
                                           (lambda (&rest _) (setq told 'sent))
                                           (lambda (&rest arguments) (setq told arguments)))
                    (drover-remote--send-actions peer)
                    (funcall answer (cdr (car asked)))
                    (when again (funcall again))
                    told))
          (should (equal (submit (lambda (callback) (funcall callback '(:out [t]) nil))) 'sent))
          (should (equal (plist-get (plist-get (car (car asked)) :args) :run) "run-1"))
          ;; What its host tells of it.
          (should (equal (submit (lambda (callback) (funcall callback '(:out ["No"] :fact ["refused"]) nil)))
                         '("No" refused)))
          (should (equal (submit (lambda (callback) (funcall callback '(:out ["No"] :fact ["unsent"]) nil)))
                         '("No" t)))
          (should (equal (submit (lambda (callback) (funcall callback '(:out ["No"]) nil))) '("No")))
          ;; Its host answered that it did not take the request: nothing done.
          (should (equal (submit (lambda (callback) (funcall callback nil "not greeted"))) '("laptop: not greeted" t)))
          ;; Its stream ended: it may have; a scheduled prompt is not asked again.
          (should (equal (submit (lambda (callback) (setq live nil) (funcall callback nil "the connection ended")))
                         '("laptop: the connection ended")))
          (should-not (drover-remote--peer-asks peer))
          (let ((drover-remote-action-timeout 0))
            (should (equal (submit (lambda (callback) (funcall callback nil "no answer in time")))
                           '("laptop: no answer in time"))))
          ;; Another action is asked again, and one asked twice may have been done the first time.
          (setq live t asked nil told nil)
          (drover-remote--act "laptop" "rename" session '(:title "B") #'ignore (lambda (why) (setq told why)))
          (drover-remote--send-actions peer)
          (setq live nil)
          (funcall (cdr (car asked)) nil "the connection ended")
          (should-not told)
          (let ((again (nth 1 (car (drover-remote--peer-asks peer)))))
            (drover-remote--drop-asks peer "laptop closed")
            (should (eq (get-text-property 0 'drover-failure told) 'lost))
            (should (functionp again)))
          ;; Never sent: nothing done.
          (setq told nil)
          (drover-remote--act "laptop" "rename" session '(:title "B") #'ignore (lambda (why) (setq told why)))
          (drover-remote--fail-outbox peer "laptop closed")
          (should (eq (get-text-property 0 'drover-failure told) 'unsent)))))))

(ert-deftest drover-remote-test-wrap-up-performed ()
  "The owner offers to wrap up the sessions it may, does it for a peer, and tells it how it ended."
  (drover-test-with-engines
    (drover-test-register-engine 'fake)
    (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "conv-a" :status 'idle)
                                     (drover-test-session "w" :engine 'fake :engine-id "conv-w" :status 'waiting))
      (setf (alist-get 'fake drover--backends)
            (append (list :submit #'ignore) (alist-get 'fake drover--backends)))
      (let ((record (drover-index-session '(fake . "a")))
            (outcomes nil)
            (begun nil))
        (should (member "wrap-up" (append (drover-remote--record-ops record) nil)))
        ;; Waiting for the user, it is not offered.
        (should-not (member "wrap-up" (append (drover-remote--record-ops (drover-index-session '(fake . "w"))) nil)))
        (cl-letf (((symbol-function 'drover-wrap-up-session)
                   (lambda (session peer) (push (list (drover-session-id session) peer) begun))))
          (let ((drover-remote--acting-peer "laptop"))
            (drover-remote--perform "wrap-up" nil record
                                    (lambda (ok &optional message) (push (list ok message) outcomes)))))
        (should (equal begun '(("a" "laptop"))))
        (should (equal outcomes '((t nil))))
        (cl-letf (((symbol-function 'drover-wrap-up-session)
                   (lambda (&rest _) (user-error "Session a cannot be wrapped up: it is archived already"))))
          (drover-remote--perform "wrap-up" nil record
                                  (lambda (ok &optional message) (push (list ok message) outcomes))))
        (should (equal (car outcomes) '(nil "Session a cannot be wrapped up: it is archived already")))
        ;; How it ended goes to the peer that asked, as a note, while connected.
        (let ((peer (drover-remote-test--peer state "laptop")))
          (setf (drover-remote--peer-connection peer) 'connection)
          (drover-remote-tell-peer "laptop" "Session a stays open: the agent asks: keep the branch?")
          (should (equal (car sent) '(connection :t "note"
                                                 :text "Session a stays open: the agent asks: keep the branch?")))
          (setf (drover-remote--peer-connection peer) nil)
          (setq sent nil)
          (drover-remote-tell-peer "laptop" "Wrapped up Session a")
          (drover-remote-tell-peer "nobody" "Wrapped up Session a")
          (should-not sent))))))

(ert-deftest drover-remote-test-work-through-offered ()
  "The owner has the sessions taking prompts work through their items, but archived ones, or tells why not."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :directory #'ignore)
    (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "conv-a" :status 'idle)
                                     (drover-test-session "u" :status 'idle))
      (drover-remote-test--peer state "phone")
      (cl-flet ((offered-p (session)
                  (member "work-through" (append (drover-remote--record-ops session) nil)))
                (perform (session)
                  (let ((outcome nil)
                        (drover-remote--acting-peer "phone"))
                    (drover-remote--perform "work-through" nil session
                                            (lambda (ok &optional message _waits data) (setq outcome (list ok message data))))
                    outcome)))
        (let ((session (drover-index-session '(fake . "a")))
              (chains nil))
          ;; No front end takes its prompts here.
          (should-not (offered-p session))
          (setf (alist-get 'fake drover--backends)
                (append (list :submit #'ignore) (alist-get 'fake drover--backends)))
          (should (offered-p session))
          (should-not (offered-p (drover-test-session "z" :engine 'fake :engine-id "conv-z" :archived t)))
          (require 'drover-items)
          (let ((drover-items-work-through-prompts '("/list" "/work")))
            (cl-letf (((symbol-function 'drover-schedule-add-chain)
                       (lambda (target prompts &rest _)
                         (push (list (plist-get target :by) (plist-get target :hidden) prompts) chains)
                         (mapcar (lambda (prompt) (list :prompt prompt)) prompts))))
              (should (equal (perform session) '(t nil ["/list" "/work"])))
              (should (equal chains '(("phone" t ("/list" "/work")))))
              (should (equal (perform (drover-index-session '(fake . "u")))
                             '(nil "Its conversation is not known yet" nil)))
              (should (length= chains 1)))))))))

(ert-deftest drover-remote-test-wrap-up-asked ()
  "A peer's session is wrapped up by its owner, when the owner offers to."
  (let ((peer (drover-remote--peer-make :name "core" :caps '("actions" "wrap-up") :state 'open :granted 'act
                                        :ops (make-hash-table :test #'equal)))
        (session (drover-session-create :backend 'remote:core :id '(fake . "a") :host "core")))
    (drover-remote--note-ops peer '(fake . "a") '(:ops ["archive" "send" "wrap-up"]))
    (should-not (drover-remote--refusal peer session "wrap-up"))
    ;; An owner of an older drover tells no such action.
    (drover-remote--note-ops peer '(fake . "a") '(:ops ["archive" "send"]))
    (should (equal (drover-remote--refusal peer session "wrap-up") "core does not wrap it up"))
    (should (equal (drover-remote--refusal peer session "archive") nil))
    (drover-remote--note-ops peer '(fake . "a") '(:ops ["send"]))
    (should (equal (drover-remote--refusal peer session "archive") "core does not archive it"))
    ;; Read access takes no action.
    (setf (drover-remote--peer-granted peer) 'read)
    (should (string-match-p "read access" (drover-remote--refusal peer session "wrap-up")))))

(ert-deftest drover-remote-test-session-ops-performed ()
  "The owner offers to fork, compact, take back and summarize its sessions, and does it for a peer."
  (drover-test-with-engines
    (drover-test-register-engine 'fake)
    (drover-remote-test-owning (list (drover-test-session "a" :engine 'fake :engine-id "conv-a" :status 'idle))
      (let ((pending '("first" "second"))
            (record nil)
            (outcomes nil))
        (setf (alist-get 'fake drover--backends)
              (append (list :fork-hidden (lambda (session then _else)
                                           (push (list :fork-hidden (drover-session-id session)) drover-test-calls)
                                           (funcall then (drover-test-session "a-fork")))
                            :pending-prompts (lambda (_session) (length pending))
                            :edit-pending #'ignore
                            :withdraw-pending (lambda (_session then _else)
                                                (funcall then (prog1 pending (setq pending nil)))))
                      (alist-get 'fake drover--backends)))
        (setq record (drover-index-session '(fake . "a")))
        (should (equal (seq-filter (lambda (op) (member op drover-remote--session-ops))
                                   (append (drover-remote--record-ops record) nil))
                       '("fork" "compact" "withdraw")))
        (cl-flet ((perform (action &optional args)
                    (drover-remote--perform action args record
                                            (lambda (ok &optional message _waits data)
                                              (push (list ok message data) outcomes)))
                    (car outcomes)))
          ;; The fork is named as asked; its key is what the answer carries.
          (should (equal (perform "fork" '(:title "Forked there")) '(t nil ["fake" "a-fork"])))
          (should (equal (seq-take drover-test-calls 2) '((:rename "a-fork" "Forked there") (:fork-hidden "a"))))
          (should (equal (perform "compact") '(t nil nil)))
          (should (equal (car drover-test-calls) '(:compact "a")))
          (should (equal (perform "withdraw") '(t nil "first\n\nsecond")))
          ;; None left: nothing to take back, and no longer offered.
          (should (equal (perform "withdraw") '(t nil nil)))
          (should-not (member "withdraw" (append (drover-remote--record-ops record) nil)))
          (should (equal (perform "summarize") '(nil "Summaries are off: see `drover-summary-mode'" nil))))
        (should (equal (drover-remote--check-args "fork" '(:title 3)) "a title of no known shape"))
        (should (equal (drover-remote--check-args "fork" nil) nil))))))

(ert-deftest drover-remote-test-fit-width-performed ()
  "The owner offers to set the width of a terminal that keeps one, and checks the width."
  (drover-remote-test-owning (list (drover-test-session "a" :status 'idle))
    (let ((record (drover-index-session '(fake . "a")))
          (outcomes nil))
      (cl-flet ((perform (columns)
                  (drover-remote--perform "fit-width" (list :columns columns) record
                                          (lambda (ok &optional message &rest _) (push (list ok message) outcomes)))
                  (car outcomes)))
        (should-not (member "fit-width" (append (drover-remote--record-ops record) nil)))
        (should (equal (perform 166) '(nil "its terminal keeps no width of its own")))
        (setf (alist-get 'fake drover--backends)
              (append (list :fit-width (lambda (session columns)
                                         (when (= columns 13) (user-error "Not a reflowing terminal"))
                                         (push (list :fit-width (drover-session-id session) columns)
                                               drover-test-calls)))
                      (alist-get 'fake drover--backends)))
        (should (member "fit-width" (append (drover-remote--record-ops record) nil)))
        (should (equal (perform 166) '(t nil)))
        (should (equal (car drover-test-calls) '(:fit-width "a" 166)))
        (should (equal (perform 13) '(nil "Not a reflowing terminal")))))
    (should (equal (drover-remote--check-args "fit-width" '(:columns 166)) '(:columns 166)))
    (dolist (columns '(nil :false 0 9 1001 16.6 "166"))
      (should (stringp (drover-remote--check-args "fit-width" (list :columns columns)))))))

(ert-deftest drover-remote-test-holding-prompts-resent ()
  "A session that begins or stops holding prompts unsent is sent anew, its record the same."
  (drover-remote-test-owning (list (drover-test-session "a" :status 'working))
    (let ((pending nil))
      (setf (alist-get 'fake drover--backends)
            (append (list :pending-prompts (lambda (_session) (length pending)) :edit-pending #'ignore
                          :withdraw-pending #'ignore)
                    (alist-get 'fake drover--backends)))
      (should (drover-remote--note state '(fake . "a")))
      (should-not (drover-remote--note state '(fake . "a")))
      (setq pending '("queued"))
      (should (drover-remote--note state '(fake . "a")))
      (should-not (drover-remote--note state '(fake . "a")))
      (setq pending nil)
      (should (drover-remote--note state '(fake . "a"))))))

(ert-deftest drover-remote-test-act-data ()
  "What an action returned travels by session, false for none, to the THEN of each."
  (let* ((drover-remote--state (drover-remote--state-make :epoch "epoch-12345"))
         (state drover-remote--state)
         (answers nil)
         (task (list :id "x-1" :out (vector t t "refused") :queued (make-vector 3 nil)
                     :waits (make-vector 3 nil) :data (vector ["fake" "f"] nil nil))))
    (drover-remote--begin-outcome state "x-1" (lambda (answer) (push answer answers)))
    (setf (drover-remote--state-tasks state) (list task))
    (drover-remote--finish-task state task)
    (should (equal (car answers) '(:out [t t "refused"] :data [["fake" "f"] :false :false])))
    ;; Nothing returned, no :data, as before.
    (let ((task (list :id "x-2" :out (vector t) :data (vector nil))))
      (drover-remote--begin-outcome state "x-2" (lambda (answer) (push answer answers)))
      (drover-remote--finish-task state task)
      (should (equal (car answers) '(:out [t]))))
    ;; Here, each THEN gets its session's, the others nothing more.
    (let ((peer (drover-remote--peer-make :name "core" :caps '("actions" "session-ops") :state 'open
                                          :granted 'act :ops (make-hash-table :test #'equal)))
          (got nil))
      (cl-letf (((symbol-function 'drover-remote--request)
                 (lambda (_peer _message callback &rest _)
                   (funcall callback (list :out [t t t] :data [["fake" "f"] :false "text"]) nil))))
        (drover-remote--send-chunk
         peer "fork" nil
         (list (list "fork" '(fake . "a") nil (lambda (&rest args) (push (cons 'a args) got)) #'ignore)
               (list "fork" '(fake . "b") nil (lambda (&rest args) (push (cons 'b args) got)) #'ignore)
               (list "fork" '(fake . "c") nil (lambda (&rest args) (push (cons 'c args) got)) #'ignore))))
      (should (equal (reverse got) '((a nil ["fake" "f"]) (b) (c nil "text")))))))

(ert-deftest drover-remote-test-session-ops-asked ()
  "A peer's session forks, compacts, gives its prompts back and is summarized only as its owner offers."
  (let ((peer (drover-remote--peer-make :name "core" :caps '("actions" "session-ops") :state 'open :granted 'act
                                        :ops (make-hash-table :test #'equal)))
        (session (drover-session-create :backend 'remote:core :id '(fake . "a") :host "core")))
    ;; Past the 16 ops an older drover kept.
    (drover-remote--note-ops peer '(fake . "a")
                             (list :ops (vconcat (make-list 20 "send") '("fork" "compact" "withdraw" "summarize"))))
    (dolist (action drover-remote--session-ops)
      (should-not (drover-remote--refusal peer session action)))
    (drover-remote--note-ops peer '(fake . "a") '(:ops ["send"]))
    (should (equal (drover-remote--refusal peer session "fork") "core does not fork it"))
    (should (equal (drover-remote--refusal peer session "withdraw") "core does not take back the prompts it holds unsent"))
    (should (equal (drover-remote--refusal peer session "summarize") "core does not summarize it anew"))))

(ert-deftest drover-remote-test-await-record ()
  "A record awaited is given once it arrives, or fails in time or as its peer closes."
  (let* ((peer (drover-remote--peer-make :name "core" :records (make-hash-table :test #'equal)))
         (record (drover-session-create :backend 'remote:core :id '(fake . "f") :host "core"))
         (outcomes nil))
    (drover-remote--await-record peer '(fake . "f") (lambda (got) (push got outcomes))
                                 (lambda (why) (push why outcomes)))
    (should-not outcomes)
    (drover-remote--awaited-arrived peer '((fake . "f")))
    (should-not outcomes)
    (puthash '(fake . "f") record (drover-remote--peer-records peer))
    (drover-remote--awaited-arrived peer '((fake . "g") (fake . "f")))
    (should (eq (car outcomes) record))
    (should-not (drover-remote--peer-awaited peer))
    ;; Held already: at once.
    (drover-remote--await-record peer '(fake . "f") (lambda (got) (push got outcomes)) #'ignore)
    (should (equal (length outcomes) 2))
    (drover-remote--await-record peer '(fake . "h") #'ignore (lambda (why) (push why outcomes)))
    (drover-remote--fail-awaited peer "core closed")
    (should (equal (car outcomes) "core closed"))
    (let ((drover-remote-request-timeout 0.05))
      (drover-remote--await-record peer '(fake . "h") #'ignore (lambda (why) (push why outcomes)))
      (with-timeout (5) (while (equal (car outcomes) "core closed") (accept-process-output nil 0.02))))
    (should (string-match-p "did not send the session's record" (car outcomes)))
    (should-not (drover-remote--peer-awaited peer))))

(ert-deftest drover-remote-test-session-ops ()
  "Another host's session forks, compacts, gives its prompts back and is summarized there."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s0"))
          (forked nil)
          (opened nil)
          (edited nil))
      ;; Forked there, the fork's record given once it came.
      (should (drover-supports-p session :fork))
      (should-not (drover-fork-refusal session))
      (drover-backend-call session :fork-hidden (lambda (fork) (setq forked fork)) (lambda (why) (setq forked why)))
      (drover-remote-test-wait (lambda () forked))
      (should (equal (drover-session-id forked) '(fake . "s0-fork")))
      (should (equal (drover-session-title forked) "Fork of s0"))
      ;; Forked from a list, it opens here as it comes.
      (cl-letf (((symbol-function 'drover-open) (lambda (session &rest _) (setq opened session))))
        (drover-fork (drover-remote-test-session "s1"))
        (drover-remote-test-wait (lambda () opened)))
      (should (equal (drover-session-id opened) '(fake . "s1-fork")))
      (drover-compact (drover-remote-test-session "s1"))
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "compact")))
      (should (equal (drover-remote-test-calls "compact") '(("compact" "s1" :false))))
      ;; Prompts held there come here to be edited, once its record tells it holds some.
      (should (zerop (drover-pending-prompts (drover-remote-test-session "s1"))))
      (drover-remote-test-command "pending" :id "s1" :texts ["First" "Second"])
      (drover-remote-test-wait (lambda () (> (drover-pending-prompts (drover-remote-test-session "s1")) 0)))
      (cl-letf (((symbol-function 'drover-prompt-edit-for)
                 (lambda (session text) (setq edited (list (drover-session-key session) text)))))
        (drover-edit-pending-prompt (drover-remote-test-session "s1"))
        (drover-remote-test-wait (lambda () edited)))
      (should (equal edited '((remote:agent fake . "s1") "First\n\nSecond")))
      (drover-remote-test-wait (lambda () (zerop (drover-pending-prompts (drover-remote-test-session "s1")))))
      (should (zerop (drover-pending-prompts (drover-remote-test-session "s1"))))
      ;; Summarized there, whatever this host's summaries.
      (should-not drover-summary-mode)
      (drover-remote-test-command "summaries")
      ;; Idle, as a session at work is summarized once its turn ends.
      (drover-remote-test-wait (lambda () (drover-supports-p (drover-remote-test-session "s0") :summarize)))
      (should (= (drover-summarize (list (drover-remote-test-session "s0"))) 1))
      (drover-remote-test-wait (lambda () (drover-session-brief (drover-remote-test-session "s0"))))
      (should (equal (drover-session-brief (drover-remote-test-session "s0")) "Done: summarized on the agent")))))

(ert-deftest drover-remote-test-opts-and-dirs ()
  "A peer reads a session's options and this host's directories, and applies options."
  (drover-remote-test-with nil
    (let ((registration (let ((process-environment (cons "DROVER_AGENT_ACCESS=full" process-environment)))
                          (drover-remote-test-start-agent dir)))
          (peer nil))
      (drover-remote-test-connect registration)
      (setq peer (drover-remote--peer "agent"))
      (should (member "opts" (drover-remote--peer-caps peer)))
      (drover-remote-test-command "sessions" :n 3)
      (drover-remote-test-synced 3)
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "opts" :key ["fake" "s1"]) 10)))
        (should-not error)
        (should (equal (plist-get reply :e) "fake"))
        (should (equal (plist-get reply :d) "/work/project/"))
        (should (equal (plist-get (plist-get reply :cur) :a) "build"))
        (should (equal (plist-get reply :set) ["agent" "variant"])))
      (should (member "options" (gethash '(fake . "s1") (drover-remote--peer-ops peer))))
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "act" :id "viewer-o-1" :action "options"
                                                                     :keys [["fake" "s1"]] :args (list :agent "plan"))
                                                         10)))
        (should-not error)
        (should (equal (plist-get reply :out) [t])))
      (drover-remote-test-synced 3 (lambda (_) (equal (drover-session-agent
                                                       (drover-index-session '(remote:agent fake . "s1")))
                                                      "plan")))
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "act" :id "viewer-o-2" :action "send"
                                                                     :keys [["fake" "s2"]]
                                                                     :args (list :text "go on" :agent "build"))
                                                         10)))
        (should-not error)
        (should (equal (plist-get reply :out) [t])))
      (let ((calls (append (plist-get (drover-remote-test-command "calls") :calls) nil)))
        (should (equal (mapcar (lambda (call) (aref call 0))
                               (seq-filter (lambda (call) (equal (aref call 1) "s2")) calls))
                       '("options" "send"))))
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "dirs" :n 10) 10)))
        (should-not error)
        (let ((entry (seq-find (lambda (e) (equal (plist-get e :d) "/work/project/")) (plist-get reply :dirs))))
          (should entry)
          (should (equal (plist-get entry :n) "project"))
          (should (= (plist-get entry :c) 3)))))))

(ert-deftest drover-remote-test-jobs ()
  "A peer schedules prompts there, follows the queue, cancels and retries them."
  (drover-remote-test-with nil
    (let ((registration (let ((process-environment (append '("DROVER_AGENT_ACCESS=act" "DROVER_AGENT_LINKABLE=1")
                                                           process-environment)))
                          (drover-remote-test-start-agent dir)))
          (messages nil)
          (peer nil))
      (drover-remote-test-connect registration)
      (setq peer (drover-remote--peer "agent"))
      (should (member "jobs" (drover-remote--peer-caps peer)))
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "jobs" :follow t) 10)))
        (should-not error)
        (should (equal (plist-get reply :jobs) [])))
      (let ((drover-remote-jobs-functions (list (lambda (_peer message) (push message messages)))))
        (let* ((at (+ (float-time) 3600))
               (schedule (list :op "schedule" :id "viewer-s-1" :key ["fake" "s1"] :text "Later, please"
                               :at at :o (list :a "plan"))))
          (pcase-let ((`(,reply ,error) (drover-remote--wait peer schedule 10)))
            (should-not error)
            (let ((job (plist-get reply :job)))
              (should (equal (plist-get job :p) "Later, please"))
              (should (equal (plist-get job :k) ["fake" "s1"]))
              (should (equal (plist-get job :st) "pending"))
              (should (equal (plist-get job :by) "viewer"))
              (should (equal (plist-get (plist-get job :o) :a) "plan"))
              (should (= (plist-get (plist-get job :w) :at) at))
              ;; Asked again, as after a lost answer: the same prompt, once.
              (pcase-let ((`(,again ,_) (drover-remote--wait peer schedule 10)))
                (should (equal (plist-get (plist-get again :job) :id) (plist-get job :id))))
              (pcase-let ((`(,reply ,_) (drover-remote--wait peer (list :op "jobs") 10)))
                (should (= (length (plist-get reply :jobs)) 1)))
              ;; Followed: the queue told as it changed.
              (drover-remote-test-wait (lambda () messages) 5)
              (should (equal (plist-get (aref (plist-get (car messages) :jobs) 0) :id) (plist-get job :id)))
              (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "unschedule" :job (plist-get job :id)) 10)))
                (should-not error)
                (should (eq (plist-get reply :ok) t)))
              (pcase-let ((`(,reply ,_) (drover-remote--wait peer (list :op "jobs") 10)))
                (should (equal (plist-get (aref (plist-get reply :jobs) 0) :st) "cancelled")))
              (pcase-let ((`(,_ ,error) (drover-remote--wait peer (list :op "retry" :job (plist-get job :id)) 10)))
                (should-not error))))
          ;; Hostile and refused schedules.
          (dolist (bad (list (list :op "schedule" :id "viewer-s-2" :key ["fake" "s1"] :text "x" :at (- (float-time) 10))
                             (list :op "schedule" :id "viewer-s-3" :key ["fake" "nope"] :text "x" :turn t)
                             (list :op "schedule" :id "viewer-s-4" :key ["fake" "s1"] :text "" :turn t)
                             (list :op "schedule" :id "viewer-s-5" :key ["fake" "s1"] :text "x" :trigger "nothing")
                             (list :op "schedule" :id "bad id" :key ["fake" "s1"] :text "x" :turn t)))
            (ert-info ((format "%S" bad))
              (should (cadr (drover-remote--wait peer bad 10))))))))))

(ert-deftest drover-remote-test-schedule-later ()
  "An agent schedules prompts on another host without waiting, the time read there, and lists them, who asked told."
  (drover-remote-test-with nil
    (let ((registration (with-environment-variables (("DROVER_AGENT_ACCESS" "act") ("DROVER_AGENT_LINKABLE" "1"))
                          (drover-remote-test-start-agent dir)))
          (peer nil)
          (session nil)
          (outcome nil))
      (drover-remote-test-connect registration)
      (setq peer (drover-remote--peer "agent"))
      (should (member "jobs-when" (drover-remote--peer-caps peer)))
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      (setq session (drover-remote--peer-session peer '(fake . "s1")))
      (should session)
      (cl-flet ((schedule (when &optional argument)
                  (setq outcome nil)
                  (drover-remote-schedule-later session when "Do it" argument "agent fake/me"
                                                (lambda (result) (setq outcome result)))
                  (drover-remote-test-wait (lambda () outcome) 10)
                  outcome))
        (let ((recurring (schedule "every weekday 9:00")))
          (should (equal (plist-get recurring :when) "every weekday at 09:00"))
          (should (> (plist-get recurring :next) (float-time)))
          (should (stringp (plist-get recurring :id))))
        (let* ((at (+ (float-time) 3600))
               (once (schedule (seconds-to-time at))))
          (should (equal (plist-get once :when) "once"))
          (should (< (abs (- (plist-get once :next) at)) 1)))
        (should (equal (plist-get (schedule "when turn ends") :when) "when its turn ends"))
        (should (plist-get (schedule "whenever it suits") :failure))
        (should (plist-get (schedule "in 1h" "something") :id))
        ;; Who asked, told there.
        (pcase-let ((`(,reply ,_) (drover-remote--wait peer (list :op "jobs") 10)))
          (should (length= (plist-get reply :jobs) 4))
          (should (seq-every-p (lambda (job) (equal (plist-get job :by) "agent fake/me on viewer"))
                               (plist-get reply :jobs))))
        ;; Told back, decoded: every host's queue, as an agent lists it.
        (let ((told nil))
          (drover-remote-schedule-jobs-later (lambda (hosts) (setq told hosts)))
          (drover-remote-test-wait (lambda () told) 10)
          (should (equal (mapcar (lambda (host) (plist-get host :host)) told) '("agent")))
          (let* ((jobs (plist-get (car told) :jobs))
                 (recurring (seq-find (lambda (job) (plist-get job :every)) jobs))
                 (after-turn (seq-find (lambda (job) (plist-get job :turn)) jobs)))
            (should (length= jobs 4))
            (should (equal (plist-get recurring :every) "every weekday at 09:00"))
            (should (> (plist-get recurring :next) (float-time)))
            (should (equal (plist-get recurring :key) '(remote:agent fake . "s1")))
            (should (equal (plist-get recurring :prompt) "Do it"))
            (should (eq (plist-get recurring :status) 'pending))
            (should (equal (plist-get recurring :by) "agent fake/me on viewer"))
            (should (< (abs (- (plist-get recurring :created) (float-time))) 60))
            (should after-turn)))
        ;; Not connected: a failure, never a signal.
        (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
        (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 10)
        (should (plist-get (schedule "in 1h") :failure))
        (let ((told nil))
          (drover-remote-schedule-jobs-later (lambda (hosts) (setq told hosts)))
          (drover-remote-test-wait (lambda () told) 10)
          (should (equal (plist-get (car told) :failure) "not connected")))))))

(ert-deftest drover-remote-test-watch-travels ()
  "A watch travels as waiting on each event, what it concerns told; peers are not offered such events."
  (require 'drover-schedule)
  (let ((drover-schedule--triggers nil))
    (drover-schedule-define-trigger 'emacs-restart "Emacs restart")
    (drover-schedule-define-trigger 'reply "Slack reply" :read #'ignore :repeat t
                                    :describe (lambda (thread) (concat "thread " thread)))
    (let (answer)
      (drover-remote-schedule--on-triggers (lambda (reply) (setq answer reply)))
      (should (equal (plist-get answer :tr) [(:n "emacs-restart" :l "Emacs restart")])))
    (let ((job (list :id "J" :link "agent-session:claude-code/x" :backend 'fake :directory "/" :title "T"
                     :prompt "Look" :after "reply:T1" :trigger 'reply :argument "T1" :repeat t
                     :due nil :status 'pending)))
      (cl-letf (((symbol-function 'drover-index-sessions) #'ignore))
        (should (equal (plist-get (drover-remote-schedule--wire-job job) :w)
                       '(:after "Slack reply" :tr "reply" :ea t :ar "thread T1" :av "T1")))
        (should (equal (plist-get (drover-remote-schedule--wire-job (list :trigger 'emacs-restart :after "k" :prompt "p"
                                                                 :status 'pending))
                                  :w)
                       '(:after "Emacs restart" :tr "emacs-restart")))
        ;; A recurring prompt travels as due at its next run, how it recurs told.
        (should (equal (plist-get (drover-remote-schedule--wire-job (list :due 100.0 :every '(:days (1 2 3 4 5) :at (9 . 0))
                                                                 :prompt "p" :status 'pending))
                                  :w)
                       '(:at 100.0 :ev "every weekday at 09:00")))))))

(ert-deftest drover-remote-test-access-none ()
  "A peer of access none is served nothing: no subscription, prefetch nor request; one of read is."
  (drover-remote-test-owning (list (drover-test-session "s1"))
    (let ((peer (drover-remote-test--peer state "aiur"))
          (replies nil)
          (prefetched nil))
      (setf (drover-remote--peer-properties peer) '(:access none))
      (puthash 'conn (list :peer "aiur") (drover-remote--state-hellos state))
      (should (eq (drover-remote--access peer) 'none))
      (cl-letf (((symbol-function 'drover-prefetch) (lambda (&rest arguments) (push arguments prefetched))))
        (drover-remote--dispatch state 'conn peer "sub" (list :epoch nil :rev nil))
        (drover-remote--dispatch state 'conn peer "pre" (list :keys [["fake" "s1"]]))
        (drover-remote--dispatch state 'conn peer "chg" (list :keys [["fake" "s1"]])))
      (should (zerop (hash-table-count (drover-remote--state-subs state))))
      (should-not prefetched)
      (should-not (seq-find (lambda (entry) (member (plist-get (cdr entry) :t) '("snap" "up"))) sent))
      (dolist (op '("jobs" "requests" "prompts" "push" "triggers"))
        (drover-remote--answer 'conn (list :op op :key ["fake" "s1"])
                               (lambda (&rest answer) (push (cons op answer) replies))))
      (should (length= replies 5))
      (dolist (reply replies)
        (should (equal (cdr reply) '(nil "not allowed"))))
      (should (seq-find (lambda (event) (string-search "serving it nothing" (nth 2 event)))
                        (drover-remote--peer-history peer)))
      ;; Read access is served.
      (setf (drover-remote--peer-properties peer) '(:access read))
      (drover-remote--dispatch state 'conn peer "sub" (list :epoch nil :rev nil))
      (should (= 1 (hash-table-count (drover-remote--state-subs state))))))
  ;; The peer told none takes it, and so asks to start nothing.
  (let ((peer (drover-remote--peer-make :name "reaver")))
    (drover-remote--dispatch (drover-remote--state-make) 'conn peer "grant" (list :access "none"))
    (should (eq (drover-remote--peer-granted peer) 'none))
    (should-not (drover-remote--allows-p 'none "send"))))

(ert-deftest drover-remote-test-viewer-units ()
  "A viewer is told by its configuration or its capabilities, and kept out of views."
  (drover-remote-test-owning nil
    (let ((phone (drover-remote-test--peer state "adept"))
          (other (drover-remote-test--peer state "core")))
      (setf (drover-remote--state-order state) '("adept" "core"))
      (should-not (drover-remote--viewer-p phone))
      (setf (drover-remote--peer-caps phone) '("bye" "viewer"))
      (should (drover-remote--viewer-p phone))
      (setf (drover-remote--peer-caps phone) nil
            (drover-remote--peer-properties phone) '(:viewer t :heartbeat (15 . 60)))
      (should (drover-remote--viewer-p phone))
      (should (equal (drover-remote--host-names) '("core")))
      (should (equal (drover-remote--heartbeat phone) '(15 . 60)))
      (should (equal (drover-remote--heartbeat other) drover-remote-heartbeat))
      (dolist (bad '((0 . 5) (5 . 5) (6 . 5) ("1" . 4) 7 nil))
        (setf (drover-remote--peer-properties other) (list :heartbeat bad))
        (should (equal (drover-remote--heartbeat other) drover-remote-heartbeat)))
      (should (string-match-p "owns no sessions" (drover-remote--new-refusal phone)))
      (setf (drover-remote--peer-properties phone) '(:viewer t :access full))
      (let (answer)
        (drover-remote--on-clone-where phone (list :directory "/x/" :home "/x/")
                                       (lambda (reply &optional error) (setq answer (list reply error))))
        (should-not (car answer))
        (should (cadr answer))))))

(ert-deftest drover-remote-test-snapshot-and-updates ()
  "Another Emacs's sessions arrive, subagents under their parents, and follow it."
  (drover-remote-test-with nil
    (let ((registration (drover-remote-test-start-agent dir)))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 30 :children 2)
      (drover-remote-test-synced 90)
      (let ((child (drover-index-session '(remote:agent fake . "s3-1"))))
        (should child)
        (should (equal (drover-session-host child) "agent"))
        (should (equal (drover-session-title child) "Subagent s3-1"))
        (should (equal (drover-index-parent '(remote:agent fake . "s3-1")) '(remote:agent fake . "s3"))))
      (should (= (plist-get (drover-remote-test-stats) :snapshots) 1))
      ;; Changes, removals and additions follow, as updates.
      (drover-remote-test-command "change" :ids ["s1" "s2"] :title "Renamed" :status "failed")
      (drover-remote-test-command "remove" :ids ["s5-0" "s5-1"])
      (drover-remote-test-command "add" :ids ["new"] :title "Brand new")
      (drover-remote-test-synced 89 (lambda (_) (equal (drover-session-title
                                                        (drover-index-session '(remote:agent fake . "s1")))
                                                       "Renamed")))
      (should (eq (drover-session-status (drover-index-session '(remote:agent fake . "s2"))) 'failed))
      (should-not (drover-index-session '(remote:agent fake . "s5-0")))
      (should (equal (drover-session-title (drover-index-session '(remote:agent fake . "new"))) "Brand new"))
      (should (= (plist-get (drover-remote-test-stats) :snapshots) 1))
      ;; What the agent holds, this host holds.
      (let ((titles (plist-get (drover-remote-test-command "titles") :titles)))
        (seq-doseq (entry titles)
          (let ((session (drover-index-session (cons 'remote:agent (cons 'fake (aref entry 0))))))
            (should session)
            (should (equal (drover-session-title session) (aref entry 1)))
            (should (equal (symbol-name (drover-session-status session)) (aref entry 2))))))
      ;; Reporting every change, branches too, its sessions are neither
      ;; listed again by the minute's refresh nor their branches read
      ;; here: their directories are on the agent.
      (should (drover-backend-property 'remote:agent :reports-changes))
      (let ((read nil) (ran nil))
        (cl-letf (((symbol-function 'drover-git-branch)
                   (lambda (directory) (push directory read) "elsewhere")))
          (let ((drover-changed-hook (list (lambda () (push drover-changed-sessions ran)))))
            (drover-index-refresh)))
        (should-not read)
        (should-not ran)
        (should (equal (drover-session-branch (drover-index-session '(remote:agent fake . "s1"))) "main")))
      ;; How the peer stands.
      (save-window-excursion
        (drover-remote-status)
        (with-current-buffer "*drover remote*"
          (should (string-match-p "connected" (buffer-string)))
          (should (string-match-p "89 sessions" (buffer-string)))
          (kill-buffer)))
      ;; Its sessions need the user here too, while it is connected.
      (should (seq-some (lambda (session) (equal (drover-session-host session) "agent"))
                        (drover-attention-sessions))))))

(ert-deftest drover-remote-test-last-reply-asked ()
  "The last reply of another host's session is asked whole; a host of an older drover tells its first lines."
  (let* ((session (drover-session-create :backend 'remote:core :id '(opencode . "ses_1") :host "core"))
         (asked nil)
         (answer nil)
         (ask (lambda (limit)
                (let ((told 'unanswered))
                  (drover-remote--last-reply 'peer session limit (lambda (value) (setq told value)))
                  told))))
    (cl-letf (((symbol-function 'drover-remote--label) (lambda (_peer) "core"))
              ((symbol-function 'drover-remote--request)
               (lambda (_peer message callback &rest _)
                 (push message asked)
                 (apply callback answer))))
      ;; Its host cut it at the bound asked, and tells its length.
      (setq answer (list (list :whole t :recap (list :reply (make-string 300 ?r) :length 900)) nil))
      (should (equal (funcall ask 300) (list :reply (make-string 300 ?r) :length 900)))
      (should (equal (car asked) '(:op "recap" :key ["opencode" "ses_1"] :whole 300)))
      ;; What it tells is bounded here again, whatever it tells.
      (should (equal (funcall ask 20) (list :reply (make-string 20 ?r) :length 900)))
      (setq answer (list (list :whole t :recap (list :reply "Whole." :length :false)) nil))
      (should (equal (funcall ask 300) '(:reply "Whole." :length nil)))
      ;; No reply yet, a failure there, and no answer.
      (setq answer (list (list :whole t :recap (list :reply :false :length :false)) nil))
      (should-not (funcall ask 300))
      (setq answer (list (list :whole t :recap (list :failure "No transcript of this conversation")) nil))
      (should (equal (funcall ask 300) '(:failure "No transcript of this conversation")))
      (setq answer (list nil "core is not connected"))
      (should (equal (funcall ask 300) '(:failure "core is not connected")))
      (setq answer (list (list :recap "odd") nil))
      (should (equal (funcall ask 300) '(:failure "core told no recap")))
      ;; An older drover ignores what was asked and tells its recap: a reply it cut ends as one cut does.
      (setq answer (list (list :recap (list :prompt "Why?" :reply "The first lines…")) nil))
      (should (equal (funcall ask 300) '(:reply "The first lines…" :cut t)))
      (setq answer (list (list :recap (list :prompt "Why?" :reply "A short reply.")) nil))
      (should (equal (funcall ask 300) '(:reply "A short reply." :cut nil)))
      (setq answer (list (list :recap (list :prompt "Why?")) nil))
      (should-not (funcall ask 300)))))

(ert-deftest drover-remote-test-recap-and-preview ()
  "Recaps and previews of another host's sessions come through it."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (let ((session (drover-index-session '(remote:agent fake . "s1")))
          (recap nil) (preview nil))
      (drover-recap session (lambda (value) (setq recap value)))
      (drover-preview session (lambda (value) (setq preview value)))
      (drover-remote-test-wait (lambda () (and recap preview)))
      (should (equal recap '(:prompt "Prompt of s1" :reply "Reply of s1" :changes (("a.el" 3 1)))))
      ;; Its last reply comes whole, where a recap tells its first lines: cut by its host
      ;; at the bound asked, with its length.
      (let* ((length (plist-get (drover-remote-test-command "reply" :id "s1" :lines 1500) :length))
             (told nil)
             (ask (lambda (function &rest arguments)
                    (setq told nil)
                    (apply function session (lambda (value) (setq told (or value 'none))) arguments)
                    (drover-remote-test-wait (lambda () told))
                    told)))
        (should (> length drover-reply-limit))
        (should (length< (plist-get (funcall ask #'drover-recap) :reply) 4002))
        (let ((whole (funcall ask #'drover-last-reply)))
          (should (equal (plist-get whole :length) length))
          (should (length= (plist-get whole :reply) drover-reply-limit))
          (should (string-prefix-p "Line 1 of the reply.\nLine 2 of the reply.\n" (plist-get whole :reply))))
        (should (equal (funcall ask #'drover-last-reply 41)
                       (list :reply "Line 1 of the reply.\nLine 2 of the reply." :length length)))
        ;; One within the bound is whole, and one that replied nothing has none.
        (drover-remote-test-command "reply" :id "s1" :text "Done.\nAll of it.")
        (should (equal (funcall ask #'drover-last-reply) '(:reply "Done.\nAll of it.")))
        (drover-remote-test-command "reply" :id "s1")
        (should (eq (funcall ask #'drover-last-reply) 'none)))
      (drover-remote-test-command "reply" :id "s1" :text "Reply of s1")
                             (should (string-prefix-p "# Preview of s1\n" preview))
      ;; Opening it shows what its host tells.
      (save-window-excursion
        (drover-open session)
        (set-buffer (drover-remote-test-opened))
        (should (derived-mode-p 'drover-remote-session-mode))
        (should (equal (drover-session-id (drover-session-at-point)) '(fake . "s1")))
        (drover-remote-test-wait (lambda () (save-excursion (goto-char (point-min))
                                                            (search-forward "Prompt of s1" nil t))))
        (should (save-excursion (goto-char (point-min)) (search-forward "Preview of s1" nil t)))
        (kill-buffer))
      ;; An unknown session is refused by its host, on one line.
      (let ((ghost (drover-copy-record session)) (answer nil))
        (setf (drover-session-id ghost) '(fake . "ghost"))
        (drover-recap ghost (lambda (value) (setq answer value)))
        (drover-remote-test-wait (lambda () answer))
        (should (string-match-p "no such session" (plist-get answer :failure))))
      ;; A link to a conversation of the agent shows it.
      (save-window-excursion
        (drover-links-open (list :engine 'fake :id "s2" :host "agent"))
        (should (equal (drover-session-id (drover-session-at-point)) '(fake . "s2")))
        (kill-buffer)))))

(ert-deftest drover-remote-test-summaries-by-their-owner ()
  "A host's sessions carry the summaries it wrote; its peers summarize none of them."
  (drover-remote-test-with nil
    (let* ((asked nil)
           (drover-summary-delay 0)
           (drover-summary-catch-up 3600)
           (drover-summary-generate-function (lambda (prompt _callback) (push prompt asked))))
      (drover-summary-mode 1)
      (unwind-protect
          (progn
            (drover-remote-test-connect (drover-remote-test-start-agent dir))
            (drover-remote-test-command "sessions" :n 3)
            (drover-remote-test-synced 3)
            (drover-remote-test-command "summaries")
            ;; The turn of s0 ends there: its owner summarizes it.
            (drover-remote-test-command "change" :ids ["s0"] :status "idle" :now t)
            (drover-remote-test-synced
             3 (lambda (_) (equal (drover-session-brief (drover-index-session '(remote:agent fake . "s0")))
                                  "Done: summarized on the agent")))
            (let ((session (drover-index-session '(remote:agent fake . "s0"))))
              (should (equal (drover-session-brief-recap session) "Its recap"))
              (should (equal (drover-session-brief-session session) "Its story on the agent."))
              (should (equal (drover-session-summary session) "Done: summarized on the agent"))
              ;; Its buffers here show its owner's brief on the session above their input.
              (let ((drover-brief--buffers (make-hash-table :test #'eq :weakness 'key)))
                (with-temp-buffer
                  (setq-local drover-session-at-point-function (lambda () session))
                  (should (equal (drover-brief-of-buffer #'ignore) "Its story on the agent.")))))
            ;; Its turns, recent as they are, are never sent from here.
            (drover-remote-test-settle 0.3)
            (should-not asked)
            (should-not (seq-some (lambda (key) (drover-session-host (drover-index-session key)))
                                  (hash-table-keys drover-summary--seen))))
        (drover-summary-mode -1)))))

(ert-deftest drover-remote-test-changes-by-their-owner ()
  "A host reads what its sessions changed for the peers showing them.
Their records tell the counts, their recaps the files; a session at
work is read once its turn ends."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (drover-remote-test-command "review-set" :lines 4)
    (drover-remote-test-command "changes")
    (cl-flet ((of (id) (drover-index-session (cons 'remote:agent (cons 'fake id)))))
      ;; Asked by a list showing them, here as its prefetch does.
      (drover-prefetch (mapcar #'of '("s0" "s1" "s2")) '(changes))
      (drover-remote-test-wait (lambda () (and (drover-session-changes (of "s0"))
                                               (drover-session-changes (of "s2")))))
      (should (equal (drover-session-changes (of "s0")) '(4 1 2)))
      (should (equal (drover-session-changes (of "s2")) '(4 1 2)))
      ;; At work: read once its turn ends.
      (should-not (drover-session-changes (of "s1")))
      (let ((recap nil))
        (drover-recap (of "s0") (lambda (value) (setq recap value)))
        (drover-remote-test-wait (lambda () recap))
        (should (equal (plist-get recap :files) '(("src/a.el" 4 1) ("gone.el" nil nil))))
        ;; Its last turn's, as before.
        (should (equal (plist-get recap :changes) '(("a.el" 3 1)))))
      (drover-remote-test-command "change" :ids ["s1"] :status "idle" :now t)
      (drover-remote-test-wait (lambda () (drover-session-changes (of "s1"))))
      (should (equal (drover-session-changes (of "s1")) '(4 1 2))))))

(ert-deftest drover-remote-test-review ()
  "The changes of another host's session come from it, bounded."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (drover-remote-test-command "review-set" :lines 3)
    (let ((session (drover-index-session '(remote:agent fake . "s1")))
          (review nil))
      (cl-flet ((fetch (scope)
                  (setq review nil)
                  (drover-review-fetch session scope (lambda (value) (setq review value)))
                  (drover-remote-test-wait (lambda () review))
                  review))
        (should (drover-reviewable-p session))
        (should (equal (drover-review-scopes-of session) '(turn session tree)))
        (fetch 'session)
        (should (equal (mapcar (lambda (file) (plist-get file :file)) (plist-get review :files))
                       '("src/a.el" "gone.el")))
        (should (equal (plist-get (car (plist-get review :files)) :patch)
                       "@@ -1,1 +1,3 @@ s1 session\n-old\n+new 1\n+new 2\n+new 3\n"))
        (should (equal (mapcar (lambda (file) (plist-get file :status)) (plist-get review :files))
                       '(modified deleted)))
        (should (equal (plist-get review :notes) '("A note")))
        (should-not (plist-get review :directory))
        ;; Its working tree, from Git there, which finds none.
        (should (plist-get (fetch 'tree) :failure))
        ;; Its review, drawn here, visits the files of that host as they are there, read only.
        (let ((work (file-name-as-directory (expand-file-name "work" dir))))
          (make-directory (expand-file-name "src" work) t)
          (write-region "(new 1)\n(new 2)\n(new 3)\n" nil (expand-file-name "src/a.el" work) nil 'silent)
          (write-region "secret" nil (expand-file-name "secret.txt" dir) nil 'silent)
          (drover-remote-test-command "change" :ids ["s1"] :directory work)
          (should (drover-remote-test-wait
                   (lambda () (equal (drover-session-directory (drover-index-session '(remote:agent fake . "s1")))
                                     work))))
          (setq session (drover-index-session '(remote:agent fake . "s1")))
          (save-window-excursion
            (with-current-buffer (drover-review session 'turn)
              (should (drover-remote-test-wait (lambda () (and drover-review--data (not drover-review--fetching)
                                                               (not drover-review--drawing)))))
              (should (string-match-p "s1 turn" (buffer-string)))
              (goto-char (point-min))
              (search-forward "+new 2")
              (save-current-buffer (drover-review-visit))
              (with-current-buffer "src/a.el (agent)"
                (should buffer-read-only)
                (should (derived-mode-p 'emacs-lisp-mode))
                (should (looking-at-p "(new 2)"))
                (kill-buffer))
              (kill-buffer)))
          ;; Only files of the session's directory, regular, are read.
          (let ((peer (drover-remote--peer "agent")))
            (dolist (path '("../secret.txt" "/etc/hosts" "src/../../secret.txt" "src"))
              (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "file" :key ["fake" "s1"]
                                                                            :scope "turn" :path path)
                                                                 10)))
                (should-not reply)
                (should (member error '("not a file of its directory" "no such file there now")))))))
        ;; Past the limit, the owner sends the counts alone, and says so.
        (drover-remote-test-command "review-set" :lines 250000)
        (fetch 'turn)
        (should-not (plist-get (car (plist-get review :files)) :patch))
        (should (equal (plist-get (car (plist-get review :files)) :additions) 250000))
        (should (seq-some (lambda (note) (string-match-p "cut past" note)) (plist-get review :notes)))))))

(ert-deftest drover-remote-test-aged-sessions ()
  "A session another host aged past its `drover-history-days' comes as an older one.
Its host lists it no longer live, and serves it with its older sessions."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (drover-remote-test-command "change" :ids ["s1"] :status "idle" :days-ago 10 :now t)
    (drover-remote-test-command "history-days" :days 7)
    (cl-flet ((listed (id) (seq-find (lambda (session) (equal (drover-session-id session) (cons 'fake id)))
                                     (drover-known-sessions))))
      (should (drover-remote-test-wait (lambda () (not (listed "s1")))))
      (should (listed "s0"))
      (drover-set-show-history t)
      (should (drover-remote-test-wait (lambda () (listed "s1"))))
      (should (equal (drover-session-host (listed "s1")) "agent"))
      (drover-set-show-history nil)
      (should-not (listed "s1")))))

(ert-deftest drover-remote-test-older-and-archived ()
  "Older and archived sessions of another host come through it, while shown."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (cl-flet ((listed (id) (seq-find (lambda (session) (equal (drover-session-id session) (cons 'fake id)))
                                     (drover-known-sessions))))
      (drover-set-show-history t)
      (drover-remote-test-wait (lambda () (listed "old2")))
      (should (equal (drover-session-host (listed "old1")) "agent"))
      (should (equal (drover-session-title (listed "old2")) "Session old2"))
      (drover-set-show-archived t)
      (drover-remote-test-wait (lambda () (listed "gone1")))
      (should (= (drover-session-archived (listed "gone1"))
                 (- 1700000000.0 (or (spyglass-connection-clock-offset
                                      (drover-remote--peer-connection (drover-remote--peer "agent")))
                                     0))))
      (drover-set-show-history nil)
      (drover-set-show-archived nil)
      (should-not (listed "old1"))
      (should-not (listed "gone1"))
      (should (listed "s1")))))

(ert-deftest drover-remote-test-reconnect-resumes ()
  "A broken stream dims the sessions, keeps them out of the count, and resumes from its revision."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 40)
    (drover-remote-test-synced 40)
    (let ((records (plist-get (drover-remote-test-stats) :records))
          (peer (drover-remote--peer "agent")))
      (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
      (drover-changed-now)
      ;; At once: stale, dimmed, out of the count, the host saying so.
      (should (memq (drover-remote--peer-state peer) '(reconnecting waiting)))
      (let ((session (drover-index-session '(remote:agent fake . "s3"))))
        (should (drover-session-stale session))
        (should-not (seq-some (lambda (s) (equal (drover-session-host s) "agent"))
                              (drover-attention-sessions)))
        (should (string-match-p "\\`reconnecting" (drover-host-state "agent"))))
      ;; Back: the changes since, not a snapshot.
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
      (drover-remote-test-synced 40 (lambda (session) (not (drover-session-stale session))))
      (should (seq-some (lambda (s) (equal (drover-session-host s) "agent")) (drover-attention-sessions)))
      (should (= (plist-get (drover-remote-test-stats) :snapshots) 1))
      (should (= (plist-get (drover-remote-test-stats) :records) records))
      ;; Changes made while the agent's streams are down come as an update.
      (drover-remote-test-command "drop")
      (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 5)
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
      (drover-remote-test-command "change" :ids ["s1" "s7"] :title "Meanwhile" :now t)
      (drover-remote-test-synced 40 (lambda (_) (equal (drover-session-title
                                                       (drover-index-session '(remote:agent fake . "s7")))
                                                      "Meanwhile")))
      (should (= (plist-get (drover-remote-test-stats) :snapshots) 1))
      (should (<= (plist-get (drover-remote-test-stats) :records) (+ records 2))))))

(ert-deftest drover-remote-test-restart-snapshot ()
  "A host starting anew sends a snapshot; meanwhile its rows stay, stale, with when it was last heard."
  (drover-remote-test-with nil
    (let ((registration (drover-remote-test-start-agent dir)))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 10 :prefix "old")
      (drover-remote-test-synced 10)
      (drover-remote-test-stop-agent)
      (drover-remote-test-wait (lambda () (drover-remote--peer-stale (drover-remote--peer "agent"))) 10)
      (drover-changed-now)
      (should (= (length (drover-remote-test-remote)) 10))
      (should (seq-every-p #'drover-session-stale (drover-remote-test-remote)))
      (should (string-match-p "last heard from" (drover-host-state "agent")))
      (should (string-match-p "(not connected)" (drover-group-label 'host "agent")))
      ;; The same host, a new Emacs: a snapshot replaces what was held.
      (drover-remote-test-start-agent dir)
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
      (drover-remote-test-command "sessions" :n 5 :prefix "new")
      (drover-remote-test-synced 5 (lambda (session) (and (not (drover-session-stale session))
                                                           (string-prefix-p "Session new"
                                                                            (drover-session-title session)))))
      (should (>= (plist-get (drover-remote-test-stats) :snapshots) 2)))))

;;;;; Nothing sent twice

(defmacro drover-remote-test-counting (&rest body)
  "Run BODY with `taken' the identifiers of the sessions peers sent, newest first."
  (declare (indent 0) (debug t))
  `(let* ((taken nil)
          (note (lambda (data &rest _) (push (aref (plist-get data :k) 1) taken))))
     (advice-add 'drover-remote-decode-record :before note)
     (unwind-protect (progn ,@body)
       (advice-remove 'drover-remote-decode-record note))))

(ert-deftest drover-remote-test-restart-sends-differences ()
  "A peer restarting its remote layer sends again only the sessions that changed."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 40)
    (drover-remote-test-synced 40)
    (let* ((peer (drover-remote--peer "agent"))
           (epoch (drover-remote--peer-epoch peer)))
      (drover-remote-test-counting
        (drover-remote-test-command "restart")
        (drover-remote-test-wait (lambda () (not (equal (drover-remote--peer-epoch peer) epoch))))
        (drover-remote-test-synced 40)
        (should (equal taken nil))))))

(ert-deftest drover-remote-test-own-restart-keeps-rows ()
  "This host restarting its remote layer lists what it held at once, and is sent nothing again."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 40)
    (drover-remote-test-synced 40)
    (drover-remote-mode 1)
    (drover-changed-now)
    (should (length= (drover-remote-test-remote) 40))
    (should (seq-every-p #'drover-session-stale (drover-remote-test-remote)))
    (drover-remote-test-synced 40 (lambda (session) (not (drover-session-stale session))))
    (should (= (or (plist-get (drover-remote-test-stats) :records) 0) 0))
    ;; Turned off, it keeps nothing.
    (drover-remote-mode -1)
    (should (zerop (hash-table-count drover-remote--held)))))

(ert-deftest drover-remote-test-archived-sends-differences ()
  "Archived sessions fetched again, on a new connection or not, go only when they changed."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (should (drover-remote-test-archived "gone1"))
    (let ((peer (drover-remote--peer "agent")))
      (cl-flet ((fetched () (drover-remote-test-wait (lambda () (not (drover-fetch-pending-p))))))
        (fetched)
        (drover-remote-test-counting
          (drover-keep-fetched '(archived))
          (fetched)
          (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
          (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
          (drover-remote-test-synced 2 (lambda (session) (not (drover-session-stale session))))
          (fetched)
          (should (drover-remote-test-archived "gone1"))
          (fetched)
          (should (equal taken nil)))))))

(ert-deftest drover-remote-test-cut-snapshot-goes-on ()
  "A snapshot cut by its stream ending goes on from what had come."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (let ((peer (drover-remote--peer "agent"))
          (cut nil))
      (drover-remote-test-counting
        (let ((stop (lambda (&rest _)
                      (when (and (not cut) (length> taken 250))
                        (setq cut t)
                        (run-at-time 0 nil #'spyglass-connection-drop-stream
                                     (drover-remote--peer-dialed peer))))))
          (advice-add 'drover-remote-decode-record :after stop)
          (unwind-protect
              (progn
                (drover-remote-test-command "sessions" :n 1000)
                (drover-remote-test-synced 1000))
            (advice-remove 'drover-remote-decode-record stop)))
        (should cut)
        (should (length= (seq-uniq taken) 1000))
        ;; Only the group the cut split comes again.  Its size depends on
        ;; where the cut falls: up to some 20 of the 1000 sessions.
        (let ((again (cl-loop for (id . before) on taken
                              when (member id before) collect id)))
          (should (length< (seq-uniq (mapcar (lambda (id)
                                               (drover-remote--group
                                                (drover-remote--place (concat "fake " id))
                                                drover-remote--group-least))
                                             again))
                           2)))))))

(ert-deftest drover-remote-test-both-dial ()
  "When both hosts dial, both keep the connection dialed by the host whose name sorts first."
  (dolist (me '("viewer" "aaa"))
    (drover-remote-test-with nil
      (let* ((drover-host me)
             (registration (drover-remote-test-start-agent dir "agent" me)))
        (drover-remote-test-connect registration)
        (drover-remote-test-command "sessions" :n 5)
        (drover-remote-test-synced 5)
        (drover-remote-test-command "dial" :name me :local spyglass-registration-file)
        (let ((kept (if (string< me "agent") 'dialed 'accepted)))
          (drover-remote-test-wait
           (lambda () (and (eq (plist-get (drover-remote-test-stats) :through) kept)
                           (eq (plist-get (drover-remote-test-stats) :dialed) (eq kept 'dialed))))
           10)
          (should (eq (plist-get (drover-remote-test-stats) :through) kept))
          (should (eq (plist-get (drover-remote-test-stats) :dialed) (eq kept 'dialed)))
          (drover-remote-test-settle 0.5)
          ;; The agent agrees, and serves this host on one connection.
          (let ((theirs (plist-get (drover-remote-test-command "stats" :peer me) :peer)))
            (should (equal (plist-get theirs :through) (if (eq kept 'dialed) "accepted" "dialed")))
            (should (equal (plist-get theirs :state) "open")))
          (should (= (plist-get (plist-get (drover-remote-test-command "stats") :owner) :subscribers) 1)))
        ;; Sessions keep coming, through the connection kept.
        (drover-remote-test-command "change" :ids ["s2"] :title "After" :now t)
        (drover-remote-test-synced 5 (lambda (_) (equal (drover-session-title
                                                        (drover-index-session '(remote:agent fake . "s2")))
                                                       "After")))))))

(ert-deftest drover-remote-test-no-relaying ()
  "Each host sends its own sessions only: none comes back, none goes on."
  (drover-remote-test-with (list (drover-test-session "v1") (drover-test-session "v2"))
    (drover-remote-test-connect (drover-remote-test-start-agent dir "agent" "viewer"))
    (drover-remote-test-command "sessions" :n 4)
    (drover-remote-test-synced 4)
    ;; The agent lists this host's two sessions, as this host's.
    (drover-remote-test-wait (lambda () (= (length (plist-get (drover-remote-test-command "hosts") :remote)) 2)))
    (let ((theirs (plist-get (drover-remote-test-command "hosts") :remote)))
      (should (equal (sort (mapcar (lambda (entry) (aref entry 1)) theirs) #'string<)
                     '("Session v1" "Session v2")))
      (should (seq-every-p (lambda (entry) (equal (aref entry 0) "viewer")) theirs)))
    ;; It serves its own four, not this host's two back.
    (should (= (plist-get (plist-get (drover-remote-test-command "stats") :owner) :served) 4))
    (drover-remote-test-settle 0.3)
    (drover-changed-now)
    (should (= (length (drover-remote-test-remote)) 4))
    (should-not (drover-remote-test-remote "viewer"))
    (should (= (length (seq-filter (lambda (s) (null (drover-session-host s))) (drover-index-sessions))) 2))))

(ert-deftest drover-remote-test-lagging-viewer ()
  "A viewer applying nothing for a while gets a session changed many times once."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (let* ((paused t)
           (hold (lambda (work peer) (unless paused (funcall work peer))))
           (messages (plist-get (drover-remote-test-stats) :messages)))
      (advice-add 'drover-remote--work :around hold)
      (unwind-protect
          (progn
            (drover-remote-test-command "churn" :id "s1" :count 300)
            (drover-remote-test-settle 0.5)
            (let ((serving (plist-get (plist-get (drover-remote-test-command "stats" :peer "viewer") :peer)
                                      :serving)))
              (should (<= (plist-get serving :dirty) 1))))
        (setq paused nil)
        (advice-remove 'drover-remote--work hold))
      (drover-remote--schedule-work (drover-remote--peer "agent"))
      (drover-remote-test-synced 3 (lambda (_) (equal (drover-session-title
                                                       (drover-index-session '(remote:agent fake . "s1")))
                                                      "Churn 299")))
      (should (<= (- (plist-get (drover-remote-test-stats) :messages) messages) 4)))))

(ert-deftest drover-remote-test-bounded-text ()
  "A title of 500 kB arrives as one line, cut; the request carrying it went in chunks."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "add" :ids ["big"] :title (concat (make-string 500000 ?t) "\nsecond line"))
    (drover-remote-test-synced 1)
    (let ((title (drover-session-title (drover-index-session '(remote:agent fake . "big")))))
      (should (<= (length title) (1+ drover-line-limit)))
      (should-not (string-search "\n" title)))
    (should (> (plist-get (spyglass-channel-stats (drover-remote--peer-connection (drover-remote--peer "agent")))
                          :chunks-out)
               0))))

(ert-deftest drover-remote-test-refusals-and-bye ()
  "A host not known is refused; a host turning the mode off takes its sessions away."
  (drover-remote-test-with nil
    (let ((registration (let ((process-environment (cons "DROVER_AGENT_STRICT=1" process-environment)))
                          (drover-remote-test-start-agent dir "agent"))))
      (setq drover-remote-peers `(("agent" :dial t :local ,registration)))
      (drover-remote-mode 1)
      (drover-remote-test-wait (lambda () (drover-remote--peer-error (drover-remote--peer "agent"))) 10)
      (should (string-match-p "agent does not know viewer"
                              (drover-remote--peer-error (drover-remote--peer "agent"))))
      (should-not (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open))
      (drover-remote-test-stop-agent))
    (drover-remote-mode -1)
    (let ((registration (drover-remote-test-start-agent dir "agent")))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      ;; This host dropping the peer from its configuration: its sessions go.
      (setq drover-remote-peers nil)
      (drover-remote-reconfigure)
      (should-not (drover-remote--peers))
      (drover-changed-now)
      (should-not (drover-remote-test-remote))
      (setq drover-remote-peers `(("agent" :dial t :local ,registration)))
      (drover-remote-reconfigure)
      (drover-remote-test-synced 2)
      ;; The agent turning its mode off: its sessions go here too.
      (drover-remote-test-command "quit" :off t)
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'closed)) 10)
      (should (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'closed))
      (drover-changed-now)
      (should-not (drover-remote-test-remote)))))

(ert-deftest drover-remote-test-reconfigured-reach ()
  "A peer reached otherwise is dialed anew; one not to be dialed any more, no more.
The same configuration applied again keeps the connection."
  (drover-remote-test-with nil
    (let* ((registration (drover-remote-test-start-agent dir))
           (moved (expand-file-name "moved.json" dir)))
      (copy-file registration moved)
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      (let* ((peer (drover-remote--peer "agent"))
             (first (drover-remote--peer-dialed peer)))
        (drover-remote-reconfigure)
        (should (eq (drover-remote--peer-dialed peer) first))
        (should (eq (drover-remote--peer-state peer) 'open))
        (setopt drover-remote-peers `(("agent" :dial t :local ,moved)))
        (drover-remote-reconfigure)
        (should (eq (spyglass-connection-state first) 'closed))
        (let ((second (drover-remote--peer-dialed peer)))
          (should (and second (not (eq second first))))
          (should (equal (drover-remote--peer-reach peer) (list :local moved)))
          (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
          (should (eq (drover-remote--peer-connection peer) second))
          (drover-remote-test-synced 2 (lambda (session) (not (drover-session-stale session))))
          (setopt drover-remote-peers `(("agent" :local ,moved)))
          (drover-remote-reconfigure)
          (should (eq (spyglass-connection-state second) 'closed))
          (should-not (drover-remote--peer-dialed peer))
          ;; Past the standby delay, still not dialed.
          (drover-remote-test-settle (+ drover-remote-standby-delay 0.5))
          (should-not (drover-remote--peer-dialed peer)))))))

(ert-deftest drover-remote-test-greet-once ()
  "Each host greets once per stream: a greeting answered is not answered back."
  (drover-remote-test-with nil
    (let ((greetings 0))
      (advice-add 'drover-remote--on-hello :before (lambda (&rest _) (cl-incf greetings))
                  '((name . drover-remote-test-greetings)))
      (unwind-protect
          (progn
            (drover-remote-test-connect (drover-remote-test-start-agent dir))
            (drover-remote-test-settle 1.0)
            ;; One greeting each way, and one more when asked: not
            ;; thousands a second, each answered back.
            (should (<= greetings 2))
            (should (= (plist-get (drover-remote-test-stats) :hellos) greetings))
            (should (<= (plist-get (plist-get (drover-remote-test-command "stats" :peer "viewer") :peer) :hellos)
                        2)))
        (advice-remove 'drover-remote--on-hello 'drover-remote-test-greetings)))))

(ert-deftest drover-remote-test-answers-survive-a-drop ()
  "A request whose stream breaks before its answer is asked again once connected anew."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (let ((session (drover-index-session '(remote:agent fake . "s1")))
          (peer (drover-remote--peer "agent"))
          (recap nil) (preview nil))
      (drover-recap session (lambda (value) (setq recap value)))
      (drover-preview session (lambda (value) (setq preview value)))
      ;; Broken before the agent could answer.
      (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
      (should-not recap)
      (should (= (length (drover-remote--peer-asks peer)) 2))
      (drover-remote-test-wait (lambda () (and recap preview)))
      (should (equal recap '(:prompt "Prompt of s1" :reply "Reply of s1" :changes (("a.el" 3 1)))))
                             (should (string-prefix-p "# Preview of s1\n" preview))
      (should-not (drover-remote--peer-asks peer))
      ;; Asked while not connected, it fails at once; a peer gone for good
      ;; fails what it was to be asked again.
      (let ((answer nil))
        (drover-remote--ask-later peer (list :op "recap") (lambda (_reply error) (setq answer error))
                                  (+ (float-time) 60))
        (drover-remote--close peer "gone")
        (should (string-match-p "closed: gone" answer))))))

(ert-deftest drover-remote-test-older-sessions-after-a-drop ()
  "Older sessions shown are fetched again from a peer connected anew, whose messages a drop lost."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((fetches 0)
          (peer (drover-remote--peer "agent")))
      (advice-add 'drover-remote--fetch :before (lambda (&rest _) (cl-incf fetches))
                  '((name . drover-remote-test-fetches)))
      (unwind-protect
          (progn
            (drover-set-show-history t)
            (should (= fetches 1))
            (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
            (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
            (should (= fetches 2))
            (drover-remote-test-wait (lambda () (seq-find (lambda (session)
                                                            (equal (drover-session-id session) '(fake . "old2")))
                                                          (drover-known-sessions))))
            (should (seq-find (lambda (session) (equal (drover-session-id session) '(fake . "old2")))
                              (drover-known-sessions))))
        (advice-remove 'drover-remote--fetch 'drover-remote-test-fetches)
        (drover-set-show-history nil)))))

(ert-deftest drover-remote-test-spyglass-errors ()
  "A write failing is quiet, spyglass dropping its stream; another error left open is told once.
Drover breaks no stream itself: spyglass drops a stream whose write
failed, and the subscription made anew resends what it lost."
  (skip-unless (drover-remote-test--available-p))
  (drover-test-with-backend nil
    (let* ((drover-remote--state (drover-remote--state-make :epoch "e1"))
           (state drover-remote--state)
           (peer (drover-remote-test--peer state "core"))
           (live '(c1 c2))
           (broken nil)
           (warnings nil)
           (drover-remote--error-grace 0)
           (drover--errors-reported (make-hash-table :test #'equal)))
      (setf (drover-remote--peer-dialed peer) 'c1)
      (puthash 'c2 (list :peer "core") (drover-remote--state-hellos state))
      (cl-letf (((symbol-function 'spyglass-connection-live-p) (lambda (c) (memq c live)))
                ((symbol-function 'spyglass-connection-drop-stream) (lambda (c) (push c broken)))
                ((symbol-function 'spyglass-reconnect) (lambda (c) (push c broken)))
                ((symbol-function 'drover-warn) (lambda (&rest args) (push (apply #'format args) warnings))))
        ;; The stream ends as the write fails: nothing told.
        (drover-remote--spyglass-error 'c1 "Sending failed: Process spyglass no longer connected to pipe")
        (setq live '(c2))
        (drover-remote--next-stream state 'c1)
        (drover-remote-test-settle 0.05)
        (should-not warnings)
        (should-not (drover-remote--peer-error peer))
        ;; Failing to connect is the peer's last error, no warning.
        (drover-remote--spyglass-error 'c1 "Cannot connect to core: refused")
        (drover-remote-test-settle 0.05)
        (should (equal (drover-remote--peer-error peer) "Cannot connect to core: refused"))
        (should-not warnings)
        ;; A write failing on a stream still open, which spyglass is to
        ;; drop: counted, neither told nor broken by drover.
        (dotimes (_ 3)
          (drover-remote--spyglass-error 'c2 "Sending failed: Connection reset by peer"))
        (drover-remote-test-settle 0.05)
        (should-not warnings)
        (should (= (plist-get (drover-remote--peer-stats peer) :write-failures) 4))
        (should (equal (drover-remote--peer-error peer) "Cannot connect to core: refused"))
        ;; Another error the stream outlives: told once.
        (dotimes (_ 3)
          (drover-remote--spyglass-error 'c2 "Unknown message type \"x\""))
        (drover-remote-test-settle 0.05)
        (should (equal warnings '("core: Unknown message type \"x\"")))
        (should (= (plist-get (drover-remote--peer-stats peer) :unexpected) 3))
        (should-not broken)
        ;; A connection drover does not use is not its own to tell.
        (drover-remote--spyglass-error 'c3 "Unknown message type \"y\"")
        (drover-remote-test-settle 0.05)
        (should (= (length warnings) 1))))))

(ert-deftest drover-remote-test-needs-spyglass-dropping-failed-writes ()
  "The remote layer refuses a spyglass that keeps a stream whose write failed."
  (skip-unless (drover-remote-test--available-p))
  (drover-test-with-backend nil
    (let ((drover-remote-mode nil)
          (drover-remote--state nil))
      (cl-letf (((symbol-function 'spyglass-reconnect) nil))
        (should-error (drover-remote-mode 1) :type 'user-error)
        (should-not drover-remote-mode)
        (should-not drover-remote--state)))))

(ert-deftest drover-remote-test-failed-write-resumes ()
  "A write failing drops its stream at once, quietly; the request it carried is answered after.
Spyglass drops a stream whose write failed: the peer reconnects, its
sessions resynchronized, without a warning nor an error kept."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (let* ((peer (drover-remote--peer "agent"))
           (connection (drover-remote--peer-connection peer))
           (process (spyglass-connection-process connection))
           (send (symbol-function 'process-send-string))
           (session (drover-index-session '(remote:agent fake . "s1")))
           (failed nil)
           (warnings nil)
           (recap nil))
      (cl-letf (((symbol-function 'drover-warn) (lambda (&rest args) (push (apply #'format args) warnings))))
        (cl-letf (((symbol-function 'process-send-string)
                   (lambda (target string)
                     (if (and (eq target process) (not failed))
                         (progn (setq failed t)
                                (signal 'file-error (list "Writing to process" "Input/output error")))
                       (funcall send target string)))))
          (drover-recap session (lambda (value) (setq recap value))))
        (should failed)
        ;; At once, not when the heartbeat times out.
        (should-not (process-live-p process))
        (should (= (plist-get (drover-remote-test-stats) :write-failures) 1))
        (drover-remote-test-wait (lambda () recap))
        (should (equal recap '(:prompt "Prompt of s1" :reply "Reply of s1" :changes (("a.el" 3 1)))))
        (drover-remote-test-wait (lambda () (and (eq (drover-remote--peer-state peer) 'open)
                                                 (not (drover-remote--peer-stale peer)))))
        (should (eq (drover-remote--peer-state peer) 'open))
        (should-not (drover-remote--peer-stale peer))
        (drover-remote-test-command "sessions" :n 4)
        (drover-remote-test-synced 4)
        (drover-remote-test-settle 0.6)
        (should-not warnings)
        (should-not (drover-remote--peer-error peer))
        (should-not (plist-get (drover-remote-test-stats) :unexpected))))))

(ert-deftest drover-remote-test-stale-out-of-count ()
  "Sessions of a host not connected are listed but leave the mode-line count."
  (require 'drover-attention)
  (drover-test-with-backend (list (drover-test-session "a" :status 'done))
    (let* ((live (drover-session-create :backend 'remote:core :id '(fake . "w") :host "core"
                                        :status 'waiting))
           (stale (drover-session-create :backend 'remote:core :id '(fake . "x") :host "core"
                                         :status 'waiting :stale 1.0)))
      (drover-test-register-simple 'remote:core (list live stale) :remote "core")
      (should (equal (mapcar #'drover-session-id (drover-attention-sessions))
                     '((fake . "w") "a")))
      (should (= (length (drover-index-sessions)) 3))
      (should (drover-attention--needs-p (drover-session-key live) live))
      (should-not (drover-attention--needs-p (drover-session-key stale) stale)))))

(ert-deftest drover-remote-test-held-is-a-revision ()
  "What a subscriber holds, :held, is a revision of this host, which every change raises.
It is no count of sessions: a peer stopped while 2549 sessions changed
some 3000 times held, resumed, the revision 5474, and was sent the 1712
sessions that changed meanwhile, once each.  Without a subscriber,
changes are not counted, and a session changed many times meanwhile is
one revision."
  (drover-remote-test-with (list (drover-test-session "a") (drover-test-session "b") (drover-test-session "c"))
    (drover-remote-test-connect (drover-remote-test-start-agent dir "agent" "viewer"))
    (cl-flet ((serving () (plist-get (drover-remote-test-stats) :serving))
              (rev () (plist-get (drover-remote-owner-stats) :rev))
              (change (id times)
                (dotimes (i times)
                  (setf (drover-session-title (drover-find 'fake id)) (format "Change %d of %s" i id))
                  (drover-backend-changed 'fake id)
                  (drover-changed-now))))
      (drover-remote-test-wait (lambda () (eql (plist-get (serving) :held) 3)))
      (should (= (rev) 3))
      (should (= (plist-get (serving) :records) 3))
      ;; Subscribed, a session changing ten times raises the revision ten
      ;; times, and is sent once, as it stands.
      (change "a" 10)
      (should (= (rev) 13))
      (drover-remote-test-wait (lambda () (eql (plist-get (serving) :held) 13)))
      (should (= (plist-get (serving) :held) 13))
      (should (= (plist-get (serving) :records) 4))
      ;; The agent's streams drop; another session changes ten times
      ;; meanwhile.  Back, the peer resumes from the revision it held,
      ;; and is sent that session, once.
      (drover-remote-test-command "drop")
      (drover-remote-test-wait (lambda () (not (serving))) 5)
      (should-not (serving))
      (change "b" 10)
      (drover-remote-test-wait (lambda () (eql (plist-get (serving) :held) 14)))
      (should (= (rev) 14))
      (should (= (plist-get (serving) :held) 14))
      (should (= (plist-get (serving) :resumes) 1))
      (should (= (plist-get (serving) :records) 1))
      (should (= (plist-get (serving) :dirty) 0)))))

(ert-deftest drover-remote-test-frozen-peer ()
  "A peer that stops answering goes stale within its heartbeat's timeout, and back after.
Its Emacs stuck, its connection stays open to the system: only the
heartbeat tells.  Spyglass looked at it every half interval, which
`drover-remote-heartbeat''s integers halved to whole seconds, 1 to 0:
a timer that never repeated, and the peer stayed open.  The timeout
is of the time this Emacs ran: the time it was kept from its timers,
as when every processor is busy, is not held against the peer (see
`spyglass--unheard'), nor counted here."
  (drover-remote-test-with nil
    (setq drover-remote-heartbeat drover-remote-test-quick-heartbeat)
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-synced 3)
    (let* ((peer (drover-remote--peer "agent"))
           (timer (spyglass-connection-timer (drover-remote--peer-connection peer))))
      (should (= (timer--repeat-delay timer) 0.5))
      (drover-remote-test-frozen dir
        (let ((ran (car (drover-remote-test-ran
                         (lambda ()
                           (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open)))
                                                    30))))))
          ;; The timeout, 4 s, and a look every half second.
          (should-not (eq (drover-remote--peer-state peer) 'open))
          (should (< ran 5.5)))
        (drover-changed-now)
        (should (= (length (drover-remote-test-remote)) 3))
        (should (seq-every-p #'drover-session-stale (drover-remote-test-remote))))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)) 30)
      (should (eq (drover-remote--peer-state peer) 'open))
      (drover-remote-test-synced 3 (lambda (session) (not (drover-session-stale session)))))))

(ert-deftest drover-remote-test-prints-in-proportion ()
  "What the remote layer keeps prints in proportion to the sessions, both ways.
Emacs prints a value whole in an error's data, or as `format' does: a
peer's or a subscriber's state, a connection, or a record received,
leading back to what holds it would print it again from each."
  (drover-remote-test-with (cl-loop for i below 200 collect (drover-test-session (format "v%d" i)))
    (drover-remote-test-connect (drover-remote-test-start-agent dir "agent" "viewer"))
    (drover-remote-test-command "sessions" :n 100 :children 1)
    (drover-remote-test-synced 200)
    (drover-remote-test-wait (lambda () (> (hash-table-count (drover-remote--state-subs drover-remote--state)) 0)))
    ;; A terminal of the agent mirrored here.
    (drover-remote-test-command "terminal" :id "s1")
    (let ((mirror (save-window-excursion (drover-remote-test-open "s1"))))
      (drover-remote-test-live mirror))
    (drover-set-show-history t)
    (drover-remote-test-wait (lambda () (drover-index-session '(remote:agent fake . "s1"))))
    (save-window-excursion
      (drover-remote-status)
      (with-current-buffer (drover-list--buffer)
        (revert-buffer)
        (unwind-protect
            (let* ((peer (drover-remote--peer "agent"))
                   (connection (drover-remote--peer-connection peer)))
              (should connection)
              ;; Recaps asked, none answered yet: each request held by
              ;; the connection, once leading back to the peer, printed
              ;; it and all its sessions again.
              (dolist (session (seq-take (drover-remote-test-remote) 50))
                (funcall (drover-backend-property 'remote:agent :recap) session #'ignore))
              (drover-test-prints-in-proportion
               400 (list (cons "a record received" (drover-index-session '(remote:agent fake . "s1")))
                         (cons "a row" (gethash '(remote:agent fake . "s1")
                                                (drover-list--model-rows drover-list--model))))))
          (drover-set-show-history nil)
          (kill-buffer)
          (kill-buffer "*drover remote*"))))))

;;;; Actions on a peer's sessions

(defun drover-remote-test-start-full (dir &rest environment)
  "Start the agent in DIR granting full access, with more ENVIRONMENT, and connect."
  (let ((process-environment (append (cons "DROVER_AGENT_ACCESS=full" environment) process-environment)))
    (drover-remote-test-connect (drover-remote-test-start-agent dir)))
  (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))
  (should (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'full)))

(defun drover-remote-test-calls (&optional action)
  "Return the agent's actions performed, of ACTION if given, as (ACTION ID ARGUMENT)."
  (seq-filter (lambda (call) (or (null action) (equal (car call) action)))
              (mapcar (lambda (call) (append call nil))
                      (plist-get (drover-remote-test-command "calls") :calls))))

(defun drover-remote-test-session (id)
  "Return this host's record of the agent's session ID, or nil."
  (drover-changed-now)
  (drover-index-session (cons 'remote:agent (cons 'fake id))))

(defun drover-remote-test-events (&optional name)
  "Return the kinds of the events of this host's link with the peer NAME, oldest first."
  (mapcar #'cadr (reverse (drover-remote--peer-history (drover-remote--peer (or name "agent"))))))

(ert-deftest drover-remote-test-actions ()
  "Each action on another host's session is performed there once, its outcome shown as its records change."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 6)
                           (drover-remote-test-synced 6)
                           (let ((done (drover-remote-test-session "s2"))
                                 (working (drover-remote-test-session "s1")))
                             (should (eq (drover-session-status done) 'done))
                             ;; What the owner allows travels with each record.
                             (should (drover-supports-p done :mark-seen))
                             (should (drover-supports-p done :delete))
                             (should (drover-archivable-p done))
                             ;; Marked seen there: its status changes there, then here.
                             (drover-mark-seen done)
                             (drover-remote-test-wait (lambda () (eq (drover-session-status (drover-remote-test-session "s2")) 'idle)))
                             (should (eq (drover-session-status (drover-remote-test-session "s2")) 'idle))
                             (drover-interrupt working)
                             (drover-remote-test-wait (lambda () (eq (drover-session-status (drover-remote-test-session "s1")) 'idle)))
                             (drover-rename (drover-remote-test-session "s3") "Renamed there")
                             (drover-remote-test-wait (lambda () (equal (drover-session-title (drover-remote-test-session "s3"))
                                                                        "Renamed there")))
                             ;; Archived there: gone from the sessions in use, listed among the archived.
                             (drover-archive (drover-remote-test-session "s4"))
                             (drover-remote-test-wait (lambda () (null (drover-remote-test-session "s4"))))
                             (should-not (drover-remote-test-session "s4"))
                             (drover-set-show-archived t)
                             (let ((archived nil))
                               (drover-remote-test-wait
                                (lambda () (setq archived (seq-find (lambda (session) (equal (drover-session-id session) '(fake . "s4")))
                                                                    (drover-known-sessions)))))
                               (should archived)
                               (should (drover-unarchivable-p archived))
                               (drover-unarchive archived))
                             (drover-remote-test-wait (lambda () (drover-remote-test-session "s4")))
                             (should (drover-remote-test-session "s4"))
                             (drover-set-show-archived nil)
                             (drover-delete (drover-remote-test-session "s5"))
                             (drover-remote-test-wait (lambda () (null (drover-remote-test-session "s5"))))
                             ;; A prompt goes to its owner, which submits it.
                             (funcall (drover-backend-property 'remote:agent :send) (drover-remote-test-session "s0") "Hello there" nil)
                             (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
                             ;; Each was performed once.
                             (should (equal (mapcar (lambda (call) (list (car call) (cadr call))) (drover-remote-test-calls))
                                            '(("mark-seen" "s2") ("interrupt" "s1") ("rename" "s3") ("archive" "s4")
                                              ("unarchive" "s4") ("delete" "s5") ("send" "s0"))))
                             (should (equal (nth 2 (car (drover-remote-test-calls "send"))) "Hello there"))
                             ;; The history of the link names each session acted on and the request, the same
                             ;; on the host that asked and on the host that performed.
                             (let* ((here (mapcar (lambda (event) (nth 2 event))
                                                  (seq-filter (lambda (event) (eq (nth 1 event) 'act))
                                                              (drover-remote--peer-history (drover-remote--peer "agent")))))
                                    (there (mapcar (lambda (event) (aref event 1))
                                                   (seq-filter (lambda (event) (equal (aref event 0) "act"))
                                                               (plist-get (drover-remote-test-command "history" :peer "viewer")
                                                                          :events))))
                                    (asked (seq-find (lambda (text) (string-prefix-p "asked it to delete" text)) here)))
                               (should (string-match "\\`asked it to delete 1 session, request \\([A-Za-z0-9._-]+\\): fake/s5 \"Session s5\"\\'"
                                                     asked))
                               (let ((request (match-string 1 asked)))
                                 (should (member (format "asked to delete 1 session, request %s: fake/s5 \"Session s5\"" request)
                                                 there)))
                               (dolist (expected '("archive 1 session, request [^:]+: fake/s4 \"Session s4\""
                                                   "unarchive 1 session, request [^:]+: fake/s4"
                                                   "send 1 session, request [^:]+: fake/s0 \"Session s0\""
                                                   "rename 1 session, request [^:]+: fake/s3 \"Session s3\""))
                                 (should (seq-some (lambda (text) (string-match-p (concat "\\`asked it to " expected) text)) here))
                                 (should (seq-some (lambda (text) (string-match-p (concat "\\`asked to " expected) text)) there)))
                               ;; Every request has an identifier of its own.
                               (should (equal (length here) (length (delete-dups (copy-sequence here))))))
                             ;; Sessions of the agent are offered to the prompt, without buffers.
                             (should (assoc (drover-remote-test-session "s0") (drover-prompt--target-sessions))))))

(ert-deftest drover-remote-test-notify ()
  "Another host keeps the choice of its sessions' notifications: asked there, told back."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s1")))
      (should-not (drover-notify-p session))
      (should (drover-notify-settable-p session))
      (drover-set-notify session t)
      (drover-remote-test-wait (lambda () (drover-notify-p (drover-remote-test-session "s1"))))
      (should (drover-notify-p (drover-remote-test-session "s1")))
      (should-not (drover-notify-p (drover-remote-test-session "s0")))
      ;; Nothing kept here.
      (should (zerop (hash-table-count (drover--choices-table (drover--notify-choice)))))
      (drover-set-notify (drover-remote-test-session "s1") nil)
      (drover-remote-test-wait (lambda () (not (drover-notify-p (drover-remote-test-session "s1")))))
      (should-not (drover-notify-p (drover-remote-test-session "s1"))))))

(ert-deftest drover-remote-test-background-work ()
  "Another host keeps whether its sessions' work left running keeps them working."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s1")))
      (should-not (drover-background-work-chosen-p session))
      (should (drover-background-work-settable-p session))
      (drover-set-background-work session t)
      (drover-remote-test-wait (lambda () (drover-background-work-chosen-p (drover-remote-test-session "s1"))))
      (should-not (drover-background-work-chosen-p (drover-remote-test-session "s0")))
      ;; Nothing kept here.
      (should (zerop (hash-table-count (drover--choices-table (drover--background-work-choice)))))
      (drover-set-background-work (drover-remote-test-session "s1") nil)
      (drover-remote-test-wait (lambda () (not (drover-background-work-chosen-p (drover-remote-test-session "s1"))))))))

(ert-deftest drover-remote-test-stall-watch ()
  "Another host keeps whether it watches its sessions for stalls."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s1")))
      (should (drover-stall-watch-p session))
      (should (drover-stall-watch-settable-p session))
      (drover-set-stall-watch session nil)
      (drover-remote-test-wait (lambda () (drover-session-unwatched (drover-remote-test-session "s1"))))
      (should-not (drover-stall-watch-p (drover-remote-test-session "s1")))
      (should (drover-stall-watch-p (drover-remote-test-session "s0")))
      ;; Nothing kept here.
      (should (zerop (hash-table-count (drover--choices-table (drover-stall--unwatched-choice)))))
      (drover-set-stall-watch (drover-remote-test-session "s1") t)
      (drover-remote-test-wait (lambda () (not (drover-session-unwatched (drover-remote-test-session "s1"))))))))

(defun drover-remote-test-archived (id)
  "Return this host's record of the agent's archived session ID, once fetched."
  (drover-keep-fetched '(archived))
  (let ((found nil))
    (drover-remote-test-wait
     (lambda () (setq found (seq-find (lambda (session) (equal (drover-session-id session) (cons 'fake id)))
                                      (drover-archived-sessions)))))
    found))

(ert-deftest drover-remote-test-send-to-archived ()
  "The prompt offers another host's archived session, which its host takes though its own lists never fetched it."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 1)
    (drover-remote-test-synced 1)
    (let ((gone (drover-remote-test-archived "gone1")))
      (should (drover-archived-takes-prompt-p gone))
      (should (assoc gone (drover-prompt--archived-targets (drover-prompt--target-sessions))))
      (funcall (drover-backend-property 'remote:agent :send) gone "Back to it" nil)
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
      (should (equal (car (drover-remote-test-calls "send")) '("send" "gone1" "Back to it"))))))

(ert-deftest drover-remote-test-build-and-go-there ()
  "Build switches another host's session to its build agent there, then sends Go ahead."
  (drover-remote-test-with nil
    (drover-test-with-engines
      (drover-test-register-engine 'fake :build-agent "review")
      (drover-remote-test-start-full dir)
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      (let ((session (drover-remote-test-session "s0")))
        ;; What the owner can change travels with the record.
        (should (drover-supports-p session :apply-options))
        (should (equal (drover-backend-call session :settable) '(:agent :variant)))
        (should (drover-build-and-go-p session))
        (drover-build-and-go session)
        (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
        (should (equal (seq-filter (lambda (call) (equal (cadr call) "s0")) (drover-remote-test-calls))
                       '(("options" "s0" "review" :false :false) ("send" "s0" "Go ahead"))))
        (drover-remote-test-wait (lambda () (equal (drover-session-agent (drover-remote-test-session "s0"))
                                                   "review")))
        (should (equal (drover-session-agent (drover-remote-test-session "s0")) "review"))))))

(ert-deftest drover-remote-test-options-refused-there ()
  "Options the owner refuses reach the failure callback, never success."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 1)
    (drover-remote-test-synced 1)
    (let ((session (drover-remote-test-session "s0"))
          (warnings nil)
          (applied nil))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format-message format-string arguments) warnings))))
        ;; Nothing chosen: nothing asked of the owner.
        (drover-backend-call session :apply-options '(:agent nil :model nil :variant nil)
                             (lambda () (setq applied 'nothing)))
        (should (eq applied 'nothing))
        (drover-backend-call session :apply-options
                             (list :model (drover-test-model "unknown" :provider-id "p"))
                             (lambda () (setq applied t))
                             (lambda (reason) (setq applied reason)))
        (drover-remote-test-wait (lambda () (stringp applied))))
      (should (string-match-p "no matching model" applied))
      (should-not warnings))))

(ert-deftest drover-remote-test-answer-request ()
  "A request of another host's session is answered here, what it asks coming from its owner."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s1"])
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (let ((asked nil))
                             (cl-letf (((symbol-function 'completing-read)
                                        (lambda (prompt collection &rest _)
                                          (setq asked (list prompt collection))
                                          "always")))
                               (drover-respond (drover-remote-test-session "s1")))
                             (should (string-match-p "Shell command: ls (Agent)" (car asked)))
                             (should (equal (cadr asked) '("once" "always" "reject"))))
                           (drover-remote-test-wait (lambda () (drover-remote-test-calls "answer")))
                           (should (equal (car (drover-remote-test-calls "answer")) '("answer" "s1" "always")))
                           (drover-remote-test-wait (lambda () (null (drover-session-requests (drover-remote-test-session "s1")))))
                           (should (eq (drover-session-status (drover-remote-test-session "s1")) 'working))))

(ert-deftest drover-remote-test-question-body-travels ()
  "A question's header, question and body travel to a peer, bounded there; an older owner's fields read as before."
  (skip-unless (drover-remote-test--available-p))
  (let* ((requests (list (list :id "form_1" :kind 'question :title "Questions"
                               :fields (list (list :key "q0" :type "string" :title "Way"
                                                   :description "Which way should the fix go?"
                                                   :body "## Context\n\nThe fix can go **left**."
                                                   :body-cut nil :options '("Left" "Right") :custom t)
                                             (list :key "q1" :type "string" :title "Notes" :description nil
                                                   :body "Cut here…" :body-cut 25000 :options nil :custom t)
                                             (list :key "q2" :type "string" :title "Name" :options nil :custom t)))))
         (bytes (spyglass-channel-encode (list :requests (drover-remote--encode-requests requests))))
         (json (json-parse-string (decode-coding-string bytes 'utf-8) :object-type 'alist :false-object :false))
         (fields (append (alist-get 'fields (aref (alist-get 'requests json) 0)) nil)))
    ;; As a phone receives them: the members a field has, and no others.
    (should (equal (mapcar (lambda (field) (mapcar #'car field)) fields)
                   '((key type title description body options custom)
                     (key type title body body-cut options custom)
                     (key type title options custom))))
    ;; As a host keeps them.
    (let ((decoded (plist-get (car (drover-remote--decode-requests
                                    (plist-get (spyglass-channel-decode bytes) :requests)))
                              :fields)))
      (should (equal (nth 0 decoded)
                     '(:key "q0" :type "string" :title "Way" :description "Which way should the fix go?"
                       :body "## Context\n\nThe fix can go **left**." :body-cut nil :options ("Left" "Right") :custom t)))
      (should (equal (plist-get (nth 1 decoded) :body) "Cut here…"))
      (should (eql (plist-get (nth 1 decoded) :body-cut) 25000))
      (should-not (plist-get (nth 2 decoded) :description))
      (should-not (plist-get (nth 2 decoded) :body))))
  ;; What a peer sends is checked and bounded again; an older owner's field tells its title alone.
  (let ((fields (plist-get (car (drover-remote--decode-requests
                                 (vector (list :id "f" :kind "question" :title "Q"
                                               :fields (vector (list :key "a" :type "string" :title "A" :body 42
                                                                     :body-cut -3 :description [1])
                                                               (list :key "b" :type "string" :title "B"
                                                                     :body (make-string 50000 ?x) :body-cut 30000)
                                                               (list :key "c" :type "string" :title "C"
                                                                     :body "short" :body-cut "many")
                                                               (list :key "d" :type "string" :title "Same"
                                                                     :description " Same\n")
                                                               (list :key "e" :type "string" :title "Which way?"
                                                                     :options ["Left"] :custom t)
                                                               (list :key "f" :type "string" :title "F"
                                                                     :body (concat (make-string drover-question-body-limit ?y) "…")
                                                                     :body-cut 30000))))))
                           :fields)))
    (should-not (plist-get (nth 0 fields) :body))
    (should-not (plist-get (nth 0 fields) :body-cut))
    (should-not (plist-get (nth 0 fields) :description))
    (should (length= (plist-get (nth 1 fields) :body) (1+ drover-question-body-limit)))
    (should (eql (plist-get (nth 1 fields) :body-cut) 50000))
    (should (equal (plist-get (nth 2 fields) :body) "short"))
    (should-not (plist-get (nth 2 fields) :body-cut))
    (should-not (plist-get (nth 3 fields) :description))
    (should (equal (nth 4 fields) '(:key "e" :type "string" :title "Which way?" :description nil
                                    :body nil :body-cut nil :options ("Left") :custom t)))
    ;; A body its owner cut is the same here, its whole length the owner's.
    (should (equal (plist-get (nth 5 fields) :body) (concat (make-string drover-question-body-limit ?y) "…")))
    (should (eql (plist-get (nth 5 fields) :body-cut) 30000))))

(defun drover-remote-test-panel-text ()
  "Return the text of opencode.el's question panel as it shows, or nil when it shows nothing.
The panel renders a body's Markdown as the transcript does, hiding the
markup: it is fontified first, as redisplay would, and invisible text
and text displayed as nothing are left out."
  (when-let* ((panel (get-buffer "*OpenCode question*")))
    (with-current-buffer panel
      (when (font-lock-specified-p t)
        (font-lock-ensure))
      (let ((pieces nil)
            (position (point-min)))
        (while (< position (point-max))
          (let ((next (next-char-property-change position (point-max))))
            (unless (or (invisible-p position) (equal (get-char-property position 'display) ""))
              (push (buffer-substring-no-properties position next) pieces))
            (setq position next)))
        (apply #'concat (nreverse pieces))))))

(ert-deftest drover-remote-test-question-in-panel ()
  "Another host's question shows in opencode.el's question panel: each field's body, then its question and options."
  (skip-unless (drover-remote-test--available-p))
  (let ((request (list :id "form_1" :kind 'question :title "Questions"
                       :fields (list (list :key "q0" :type "string" :title "Way"
                                           :description "Which way should the fix go?"
                                           :body "## Context\n\nThe fix can go **left**, which is cheap."
                                           :options '("Left" "Right") :custom t)
                                     (list :key "q1" :type "string" :title "Notes"
                                           :body "Cut here…" :body-cut 25000 :custom t))))
        (session (drover-test-session "s1" :title "Fix work"))
        (sent nil))
    (cl-letf (((symbol-function 'drover-remote--act)
               (lambda (_name action _session args &rest _) (push (list action args) sent)))
              ((symbol-function 'drover-remote--peer) #'ignore))
      (save-window-excursion
        (delete-other-windows)
        (unwind-protect
            (progn
              (drover-remote--ask-question "core" session request "Core")
              (should (eq (window-buffer (selected-window)) (get-buffer "*OpenCode question*")))
              (let ((text (drover-remote-test-panel-text)))
                ;; The session and its host, the body as Markdown, the question, its options.
                (should (string-prefix-p "Fix work  Core\n\n" text))
                (let ((positions (mapcar (lambda (piece) (or (string-search piece text) (error "Not shown: %s" piece)))
                                         '("Context" "The fix can go left, which is cheap."
                                           "❓ Which way should the fix go?" "1. Left" "2. Right" "3. "))))
                  (should (equal positions (sort positions :lessp #'<))))
                (should-not (string-search "**" text)))
              (execute-kbd-macro (kbd "1"))
              ;; The second field's body says its owner cut it.
              (let ((text (drover-remote-test-panel-text)))
                (should (string-search "Cut here…" text))
                (should (string-search "The rest of the body is cut: it has 25000 characters in all." text))
                (should (string-search "❓ Notes" text)))
              ;; Put away from its field, where q types, and asked again, it shows where it was.
              (execute-kbd-macro (kbd "C-g"))
              (should-not (get-buffer "*OpenCode question*"))
              (drover-remote--ask-question "core" session request "Core")
              (should (string-search "❓ Notes" (drover-remote-test-panel-text)))
              (execute-kbd-macro (kbd "N o n e RET RET")))
          (opencode-question-close))))
    (should (equal sent '(("answer" (:request "form_1" :answer [["q0" "Left"] ["q1" "None"]])))))
    (should (zerop (hash-table-count drover-remote--questions)))))

(ert-deftest drover-remote-test-answer-question-with-body ()
  "A question of another host's session shows here the body and question its owner tells, and is answered there."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s1"] :question t)
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (save-window-excursion
                             (delete-other-windows)
                             (unwind-protect
                                 (progn
                                   (drover-respond (drover-remote-test-session "s1"))
                                   (let ((text (drover-remote-test-panel-text)))
                                     (dolist (piece '("The fix can go" "which is cheap" "❓ Which way should the fix go?"
                                                      "1. Left" "2. Right"))
                                       (should (string-search piece text))))
                                   (execute-kbd-macro (kbd "1"))
                                   (let ((text (drover-remote-test-panel-text)))
                                     (dolist (piece '("A long note…" "The rest of the body is cut: it has 25000 characters in all."
                                                      "❓ Anything else?"))
                                       (should (string-search piece text))))
                                   (execute-kbd-macro (kbd "N o t h i n g RET RET"))
                                   (should-not (get-buffer "*OpenCode question*")))
                               (opencode-question-close)))
                           (drover-remote-test-wait (lambda () (drover-remote-test-calls "answer")))
                           (should (equal (car (drover-remote-test-calls "answer")) '("answer" "s1" "q0=Left q1=Nothing")))))

(ert-deftest drover-remote-test-agent-operations ()
  "The proxy submits, tells what requests ask and answers them without asking, as agents act."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s1"])
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (let ((session (drover-remote-test-session "s1"))
                                 (submitted nil)
                                 (requests nil)
                                 (answered nil))
                             (should (drover-supports-p session :submit))
                             (should (drover-supports-p session :answer))
                             (drover-backend-call (drover-remote-test-session "s0") :submit "Hello there"
                                                  (lambda () (setq submitted t))
                                                  (lambda (message) (setq submitted message)))
                             (drover-remote-test-wait (lambda () submitted))
                             (should (eq submitted t))
                             (should (equal (nth 2 (car (drover-remote-test-calls "send"))) "Hello there"))
                             (drover-backend-call session :requests (lambda (value) (setq requests (or value 'none))))
                             (drover-remote-test-wait (lambda () requests))
                             (should (equal (plist-get (car requests) :choices) '("once" "always" "reject")))
                             (drover-backend-call session :answer (plist-get (car requests) :id) '(:decision "once")
                                                  (lambda () (setq answered t))
                                                  (lambda (message) (setq answered message)))
                             (drover-remote-test-wait (lambda () answered))
                             (should (eq answered t))
                             (should (equal (car (drover-remote-test-calls "answer")) '("answer" "s1" "once"))))))

(defmacro drover-remote-test-answering (key &rest body)
  "Run BODY with the question on a session waiting on its user answered KEY.
The choices offered go to `offered', as their names."
  (declare (indent 1) (debug t))
  `(let ((offered nil))
     (cl-letf (((symbol-function 'read-multiple-choice)
                (lambda (_prompt choices &rest _)
                  (setq offered (mapcar #'cadr choices))
                  (assq ,key choices))))
       ,@body)))

(ert-deftest drover-remote-test-pending-dismiss ()
  "A prompt sent past the requests of another host's session has its owner dismiss them, then submit it."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s1"])
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (let ((session (drover-remote-test-session "s1")))
                             (should (drover-supports-p session :dismiss))
                             (should (member "dismiss" (gethash (drover-session-id session)
                                                                (drover-remote--peer-ops (drover-remote--peer "agent")))))
                             (drover-remote-test-answering ?s
                               (let ((token (drover-backend-call session :check "Do this instead" nil)))
                                 (should (equal offered '("send" "queue" "answer" "cancel" "discard")))
                                 (should (equal token '(:pending dismiss)))
                                 (should-not (drover-backend-call session :waits token))
                                 (drover-backend-call session :send "Do this instead" token)))
                             (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
                             (should (equal (mapcar (lambda (call) (list (car call) (cadr call))) (drover-remote-test-calls))
                                            '(("dismiss" "s1") ("send" "s1"))))
                             (should (equal (nth 2 (car (drover-remote-test-calls "send"))) "Do this instead"))
                             (drover-remote-test-wait (lambda () (eq (drover-session-status (drover-remote-test-session "s1")) 'working)))
                             (should-not (drover-session-requests (drover-remote-test-session "s1"))))))

(ert-deftest drover-remote-test-pending-queue ()
  "A prompt queued behind the requests goes to its owner as is, which tells it waits."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s1"])
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (let ((session (drover-remote-test-session "s1"))
                                 (messages nil))
                             (drover-remote-test-answering ?q
                               (let ((token (drover-backend-call session :check "Then this" nil)))
                                 (should (equal token '(:pending queue)))
                                 (should (drover-backend-call session :waits token))
                                 (cl-letf (((symbol-function 'drover-message)
                                            (lambda (format &rest args) (push (apply #'format format args) messages))))
                                   (drover-backend-call session :send "Then this" token)
                                   (drover-remote-test-wait (lambda () messages)))))
                             (should (equal (mapcar #'car (drover-remote-test-calls)) '("send")))
                             (should (string-match-p "waits on a request: the prompt goes once it is settled" (car messages)))
                             (should (eq (drover-session-status (drover-remote-test-session "s1")) 'waiting))
                             ;; A session waiting on nothing asks nothing.
                             (cl-letf (((symbol-function 'read-multiple-choice) (lambda (&rest _) (error "Asked"))))
                               (should-not (drover-backend-call (drover-remote-test-session "s0") :check "Hi" nil))))))

(ert-deftest drover-remote-test-dismiss-action ()
  "Dismissing another host's requests is its owner's action; without the op, sending past them is not offered."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 2)
                           (drover-remote-test-command "ask" :ids ["s0" "s1"])
                           (drover-remote-test-synced 2 (lambda (_) (drover-session-requests (drover-remote-test-session "s1"))))
                           (cl-letf (((symbol-function 'drover--confirm) #'ignore))
                             (drover-dismiss (drover-remote-test-session "s0")))
                           (drover-remote-test-wait (lambda () (drover-remote-test-calls "dismiss")))
                           (should (equal (car (drover-remote-test-calls "dismiss")) '("dismiss" "s0" :false)))
                           (drover-remote-test-wait (lambda () (null (drover-session-requests (drover-remote-test-session "s0")))))
                           ;; An owner that does not dismiss them, as an older drover.
                           (let ((session (drover-remote-test-session "s1")))
                             (puthash (drover-session-id session) '("send" "answer")
                                      (drover-remote--peer-ops (drover-remote--peer "agent")))
                             (should-not (drover-supports-p session :dismiss))
                             (drover-remote-test-answering ?q
                               (drover-backend-call session :check "Go" nil)
                               (should (equal offered '("queue" "answer" "cancel" "discard")))))))

(ert-deftest drover-remote-test-respond-in-terminal ()
  "A request its owner answers for no other host is answered in the session's buffer here."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 1)
                           (drover-remote-test-command "ask" :ids ["s0"])
                           (drover-remote-test-synced 1 (lambda (_) (drover-session-requests (drover-remote-test-session "s0"))))
                           (let ((session (drover-remote-test-session "s0"))
                                 (opened nil))
                             (puthash (drover-session-id session) '("send")
                                      (drover-remote--peer-ops (drover-remote--peer "agent")))
                             (should (drover-supports-p session :respond))
                             (should (eq (drover-session-to-answer session) session))
                             (cl-letf (((symbol-function 'drover-open) (lambda (target &rest _) (setq opened target))))
                               (drover-respond session))
                             (should (eq opened session))
                             (should-not (drover-remote-test-calls "answer")))))

(ert-deftest drover-remote-test-refused-by-access ()
  "A peer of read access acts on nothing: greyed out here, refused there whatever is asked, told once."
  (drover-remote-test-with nil
                           (drover-remote-test-connect (drover-remote-test-start-agent dir))
                           (drover-remote-test-command "sessions" :n 3)
                           (drover-remote-test-synced 3)
                           (drover-remote-test-wait (lambda () (drover-remote--peer-granted (drover-remote--peer "agent"))))
                           (let ((session (drover-remote-test-session "s2"))
                                 (peer (drover-remote--peer "agent")))
                             (should (eq (drover-remote--peer-granted peer) 'read))
                             (should-not (drover-supports-p session :mark-seen))
                             (should-not (drover-archivable-p session))
                             ;; Recaps still come.
                             (should (drover-supports-p session :recap))
                             (should (string-match-p "grants this host read access"
                                                     (cadr (should-error (drover-mark-seen session) :type 'user-error))))
                             ;; Asked anyway, past this host's checks: refused there.
                             (let ((outcome nil))
                               (drover-remote--send-chunk peer "mark-seen" nil
                                                          (list (list "mark-seen" '(fake . "s2") nil
                                                                      (lambda () (setq outcome 'done))
                                                                      (lambda (message) (setq outcome message)))))
                               (drover-remote-test-wait (lambda () outcome))
                               (should (stringp outcome))
                               (should (string-match-p "read access" outcome)))
                             (should-not (drover-remote-test-calls))
                             (should (member "refused" (mapcar (lambda (event) (aref event 0))
                                                               (plist-get (drover-remote-test-command "history" :peer "viewer")
                                                                          :events)))))))

(ert-deftest drover-remote-test-action-survives-a-drop ()
  "An action whose stream breaks before its answer is asked again, and performed once."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 3)
                           (drover-remote-test-synced 3)
                           (drover-remote-test-command "hold")
                           (let ((outcome nil)
                                 (peer (drover-remote--peer "agent")))
                             (drover--call-confirming (drover-remote-test-session "s2") :mark-seen
                                                      (lambda () (setq outcome 'done)) (lambda (message) (setq outcome message)))
                             (drover-remote-test-wait (lambda () (drover-remote-test-calls "mark-seen")))
                             (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
                             (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 5)
                             (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
                             (drover-remote-test-settle 0.3)
                             (drover-remote-test-command "release")
                             (drover-remote-test-wait (lambda () outcome))
                             (should (eq outcome 'done))
                             (should (= (length (drover-remote-test-calls "mark-seen")) 1)))))

(ert-deftest drover-remote-test-action-times-out ()
  "An action whose peer never answers fails at its deadline, on one line."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 3)
                           (drover-remote-test-synced 3)
                           (drover-remote-test-command "hold")
                           (let ((outcome nil)
                                 (drover-remote-action-timeout 1.5))
                             (drover--call-confirming (drover-remote-test-session "s2") :mark-seen
                                                      (lambda () (setq outcome 'done)) (lambda (message) (setq outcome message)))
                             ;; Its peer gone meanwhile, for longer than the action waits.
                             (drover-remote-test-command "drop" :away 5)
                             (drover-remote-test-wait (lambda () outcome) 10)
                             (should (stringp outcome))
                             (should (string-match-p "\\`Agent: \\|did not come back" outcome))
                             (should-not (string-search "\n" outcome)))))

(ert-deftest drover-remote-test-act-idle-while-in-flight ()
  "Asked to act on more sessions than may be in flight, the owner waits idle for answers.
Its runner came back at once while all its requests awaited answers,
again and again: a timer always due keeps an interactive Emacs from
reading any process, so the answers never came, and 32 of 33 sessions
marked seen from another host failed, their connections never seen
open.  Batch Emacs reads processes anyway, so the test counts the runs."
  (skip-unless (drover-remote-test--available-p))
  (drover-test-with-backend nil
                            (let* ((drover-remote--state (drover-remote--state-make :epoch "e1"))
                                   (state drover-remote--state)
                                   (peer (drover-remote-test--peer state "core"))
                                   (drover-bulk-requests 3)
                                   (settles nil)
                                   (runs 0)
                                   (answers nil))
                              (setf (drover-remote--peer-properties peer) '(:access full))
                              (cl-letf (((symbol-function 'drover-remote--owner-record)
                                         (lambda (key _action) (drover-test-session (cdr key))))
                                        ((symbol-function 'drover-remote--perform)
                                         (lambda (_action _args record settle)
                                           (setq settles (append settles (list (cons (drover-session-id record) settle)))))))
                                (advice-add 'drover-remote--run :before (lambda (&rest _) (cl-incf runs))
                                            '((name . drover-remote-test-runs)))
                                (unwind-protect
                                    (progn
                                      (drover-remote--on-act state peer
                                                             (list :id "core-1" :action "mark-seen"
                                                                   :keys (vconcat (mapcar (lambda (n) (vector "fake" (format "s%d" n)))
                                                                                          (number-sequence 1 7))))
                                                             (lambda (answer &rest _) (push answer answers)))
                                      (drover-remote-test-settle 0.1)
                                      (should (equal (mapcar #'car settles) '("s1" "s2" "s3")))
                                      (should-not (drover-remote--state-runner state))
                                      (let ((idle runs))
                                        (drover-remote-test-settle 0.2)
                                        (should (= runs idle)))
                                      ;; Each answer sends the next, and no more.
                                      (funcall (cdr (nth 1 settles)) t)
                                      (drover-remote-test-settle 0.05)
                                      (should (equal (mapcar #'car settles) '("s1" "s2" "s3" "s4")))
                                      (should-not (drover-remote--state-runner state))
                                      (drover-remote-test-wait
                                       (lambda ()
                                         (dolist (pending settles) (funcall (cdr pending) t))
                                         answers)
                                       5)
                                      (should (equal (mapcar #'car settles) '("s1" "s2" "s3" "s4" "s5" "s6" "s7")))
                                      (should (equal answers (list (list :out (make-vector 7 t)))))
                                      (should (zerop (drover-remote--state-flight state))))
                                  (advice-remove 'drover-remote--run 'drover-remote-test-runs)
                                  (dolist (timer (list (drover-remote--state-runner state) (drover-remote--state-watch state)))
                                    (when (timerp timer) (cancel-timer timer))))))))
(ert-deftest drover-remote-test-bulk-batched ()
  "Archiving hundreds of another host's sessions goes in a few requests, reported once."
  (drover-remote-test-with nil
                           (drover-remote-test-start-full dir)
                           (drover-remote-test-command "sessions" :n 300)
                           (drover-remote-test-synced 300)
                           (let ((messages nil))
                             (cl-letf (((symbol-function 'message)
                                        (lambda (format-string &rest args)
                                          (when format-string (push (apply #'format format-string args) messages)))))
                               (drover-archive (drover-remote-test-remote))
                               (drover-remote-test-wait (lambda () (null drover--bulk-jobs)) 30))
                             (should (= (length (drover-remote-test-calls "archive")) 300))
                             (should (seq-some (lambda (text) (string-match-p "\\`Archived 300 sessions" text)) messages))
                             (drover-remote-test-synced 0)
                             (should (= (plist-get (drover-remote-test-stats) :actions-sent) 300))
                             ;; Requests of 100 sessions at most, and few; each names every session it
                             ;; archived, by its key, in the history, which stays within its bound.
                             (let* ((events (plist-get (drover-remote-test-command "history" :peer "viewer") :events))
                                    (acts (seq-filter (lambda (event) (equal (aref event 0) "act")) events))
                                    (asked (seq-count (lambda (event) (string-prefix-p "asked to archive" (aref event 1))) acts)))
                               (should (<= 3 asked 8))
                               (should (<= (length events) drover-remote-history-size))
                               (dolist (event acts)
                                 (should (<= (length (aref event 1)) (1+ drover-remote-history-action-line))))
                               (let ((named 0))
                                 (dolist (event acts)
                                   (let ((start 0))
                                     (while (string-match "fake/s[0-9]+" (aref event 1) start)
                                       (setq named (1+ named)
                                             start (match-end 0)))))
                                 ;; All of those the history still holds: the last requests whole.
                                 (should (>= named 100)))))))

;;;; The link

(ert-deftest drover-remote-test-history-bounded ()
  "Each peer keeps the last events of its link, errors with their messages, bounded."
  (skip-unless (drover-remote-test--available-p))
  (let ((peer (drover-remote--peer-make :name "core")))
    (dotimes (i 100)
      (drover-remote--event peer 'drop "stream ended %d" i))
    (should (= (length (drover-remote--peer-history peer)) drover-remote-history-size))
    (should (equal (nth 2 (car (drover-remote--peer-history peer))) "stream ended 99"))
    (drover-remote--fail peer (concat "Error in filter: (excessive-lisp-nesting 1601) " (make-string 5000 ?x)))
    (let ((event (car (drover-remote--peer-history peer))))
      (should (eq (nth 1 event) 'error))
      (should (string-match-p "excessive-lisp-nesting" (nth 2 event)))
      (should (<= (length (nth 2 event)) 201)))
    ;; The last error stays, with its time.
    (should (string-match-p "excessive-lisp-nesting" (drover-remote--peer-error peer)))
    (should (drover-remote--peer-error-time peer))))

(ert-deftest drover-remote-test-history-names-actions ()
  "An action's entry names its sessions and its request; deletions, archives and sends name every one."
  (skip-unless (drover-remote-test--available-p))
  (let ((peer (drover-remote--peer-make :name "core")))
    (cl-flet ((texts () (mapcar (lambda (event) (nth 2 event)) (reverse (drover-remote--peer-history peer))))
              (sessions (count) (mapcar (lambda (index)
                                          (cons (cons 'opencode (format "ses_dec5d6f72ffeRo3yL2gf2oD%03d" index))
                                                (format "Session number %d of the list" index)))
                                        (number-sequence 1 count))))
      ;; One session deleted: its key, as the tools name it, its title, the request.
      (drover-remote--note-action peer "asked to" "delete" "core-1a2b3c4d-17"
                                  '(((opencode . "ses_dec5d6f72ffeRo3yL2gf2oDZdj") . "Fix the login redirect")))
      (should (equal (texts)
                     '("asked to delete 1 session, request core-1a2b3c4d-17: opencode/ses_dec5d6f72ffeRo3yL2gf2oDZdj \"Fix the login redirect\"")))
      ;; A title is cut, one unknown left out, a key that is none told so.
      (setf (drover-remote--peer-history peer) nil)
      (drover-remote--note-action peer "asked it to" "delete" "r-2"
                                  (list (cons '(opencode . "ses_a") (make-string 300 ?t)) '((fake . "b")) '(nil)))
      (should (equal (texts)
                     (list (format "asked it to delete 3 sessions, request r-2: opencode/ses_a \"%s…\"; fake/b; ?"
                                   (make-string 60 ?t)))))
      ;; A hundred archived: every one named, by its key past the first entry, in a few bounded entries.
      (setf (drover-remote--peer-history peer) nil)
      (drover-remote--note-action peer "asked to" "archive" "r-3" (sessions 100))
      (let ((all (texts)))
        (should (<= 2 (length all) 10))
        (should (string-prefix-p "asked to archive 100 sessions, request r-3: opencode/ses_dec5d6f72ffeRo3yL2gf2oD001 \"Session number 1 of the list\"; "
                                 (car all)))
        (should (string-match-p "\\`request r-3, to archive, [0-9]+ more: opencode/" (cadr all)))
        (should-not (string-search "Session number" (cadr all)))
        (dolist (text all)
          (should (length< text (+ 2 drover-remote-history-action-line))))
        (dotimes (index 100)
          (should (seq-some (lambda (text) (string-search (format "ses_dec5d6f72ffeRo3yL2gf2oD%03d" (1+ index)) text)) all))))
      ;; Any other action names those that fit in one entry, and counts the others.
      (setf (drover-remote--peer-history peer) nil)
      (drover-remote--note-action peer "asked to" "mark-seen" "r-4" (sessions 100))
      (should (length= (texts) 1))
      (should (string-match-p "; \\+9[0-9] more\\'" (car (texts))))
      (should (length< (car (texts)) (+ 2 drover-remote-history-action-line)))
      ;; A prompt sent the same session again is counted on its entry, which tells the last request.
      (setf (drover-remote--peer-history peer) nil)
      (dotimes (index 5)
        (drover-remote--note-action peer "asked to" "send" (format "r-%d" (+ 10 index)) (sessions 1)))
      (should (length= (drover-remote--peer-history peer) 1))
      (should (eql (nth 3 (car (drover-remote--peer-history peer))) 5))
      (should (string-prefix-p "asked to send 1 session, request r-14: " (car (texts))))
      (drover-remote--note-action peer "asked to" "send" "r-20" (sessions 2))
      (should (length= (drover-remote--peer-history peer) 2))
      ;; What a request did not do is told, each session with why; nothing when all was done.
      (setf (drover-remote--peer-history peer) nil)
      (drover-remote--note-failures peer "did not" "delete" "r-5" '("opencode/a" "opencode/b") '(t t))
      (should-not (texts))
      (drover-remote--note-failures peer "did not" "delete" "r-5" '("opencode/a" "opencode/b")
                                    '(t "no such session here"))
      (should (equal (texts) '("request r-5: did not delete 1 of 2 sessions: opencode/b: no such session here")))
      ;; The history keeps its bound, whatever is asked.
      (dotimes (index 30)
        (drover-remote--note-action peer "asked to" "delete" (format "r-%d" (+ 100 index)) (sessions 100)))
      (should (length= (drover-remote--peer-history peer) drover-remote-history-size)))))

(ert-deftest drover-remote-test-history-names-opencode-requests ()
  "What a request relayed to an OpenCode service deletes, archives or prompts is noted with its session."
  (skip-unless (drover-remote-test--available-p))
  (should (equal (drover-remote--oc-action 'delete "/api/session/ses_1" nil) '("delete" . "ses_1")))
  (should (equal (drover-remote--oc-action 'delete "/api/session/ses_1?directory=%2Ftmp" :false) '("delete" . "ses_1")))
  (should (equal (drover-remote--oc-action 'patch "/api/session/ses_1" "{\"archived\":true}") '("archive" . "ses_1")))
  (should (equal (drover-remote--oc-action 'patch "/api/session/ses_1" "{\"archived\":false}") '("unarchive" . "ses_1")))
  (should (equal (drover-remote--oc-action 'patch "/api/session/ses_1" "{\"title\":\"New\"}") '("rename" . "ses_1")))
  (should (equal (drover-remote--oc-action 'patch "/api/session/ses_1" "not JSON") '("change" . "ses_1")))
  (should (equal (drover-remote--oc-action 'post "/api/session/ses_1/prompt" "{}") '("send" . "ses_1")))
  (should (equal (drover-remote--oc-action 'post "/api/session/ses_1/command" "{}") '("send" . "ses_1")))
  ;; Reading, and what changes no session as a whole, is not.
  (should-not (drover-remote--oc-action 'get "/api/session/ses_1" nil))
  (should-not (drover-remote--oc-action 'delete "/api/session/ses_1/form/frm_1" nil))
  (should-not (drover-remote--oc-action 'post "/api/session/ses_1/permission/per_1" "{}"))
  (should-not (drover-remote--oc-action 'post "/api/session" "{}"))
  (let ((peer (drover-remote--peer-make :name "core"))
        (record (drover-session-create :backend 'opencode :id "ses_1" :title "Fix the login redirect")))
    (drover-remote--oc-note peer "asked OpenCode to" '("delete" . "ses_1") "core-1a2b3c4d-18" record)
    (drover-remote--oc-note peer "OpenCode did not" '("delete" . "ses_1") "core-1a2b3c4d-18" record "HTTP 404")
    ;; An identifier that is none, as an older drover sends none, is left out.
    (drover-remote--oc-note peer "asked OpenCode to" '("archive" . "ses_2") "not an identifier!" nil)
    (dotimes (_ 3)
      (drover-remote--oc-note peer "asked OpenCode to" '("send" . "ses_1") (format "r-%d" (random 1000)) record))
    (let ((history (reverse (drover-remote--peer-history peer))))
      (should (equal (mapcar (lambda (event) (list (nth 1 event) (nth 3 event))) history)
                     '((opencode 1) (opencode 1) (opencode 1) (opencode 3))))
      (should (equal (seq-take (mapcar (lambda (event) (nth 2 event)) history) 3)
                     '("asked OpenCode to delete opencode/ses_1 \"Fix the login redirect\", request core-1a2b3c4d-18"
                       "OpenCode did not delete opencode/ses_1 \"Fix the login redirect\", request core-1a2b3c4d-18: HTTP 404"
                       "asked OpenCode to archive opencode/ses_2")))
      (should (string-match-p "\\`asked OpenCode to send opencode/ses_1 \"Fix the login redirect\", request r-[0-9]+\\'"
                              (nth 2 (nth 3 history)))))))

(ert-deftest drover-remote-test-greeting-keeps-every-capability ()
  "A greeting telling every capability of this drover keeps them all, the last too; strange ones go, bounded."
  (skip-unless (drover-remote-test--available-p))
  (let ((peer (drover-remote--peer-make :name "core"))
        (sent nil))
    (cl-letf (((symbol-function 'drover-remote--send) (lambda (_connection message) (push message sent))))
      (drover-remote--greeted peer nil (list :caps (vconcat drover-remote-capabilities)))
      (should (equal (drover-remote--peer-caps peer) drover-remote-capabilities))
      (should (member "queued" (drover-remote--peer-caps peer)))
      (drover-remote--greeted peer nil (list :caps (vconcat (list 1 (make-string 500000 ?x) "actions")
                                                            (make-list 1000 "more"))))
      (should (equal (car (drover-remote--peer-caps peer)) "actions"))
      (should (= (length (drover-remote--peer-caps peer)) (- drover-remote-capabilities-limit 2))))
    (should (equal (plist-get (car sent) :t) "grant"))))

(ert-deftest drover-remote-test-older-host-refused ()
  "A host whose drover tells fewer capabilities than this one is refused until updated.
Every host updates from the same drover, so nothing is asked of a host
running an older one, and its error names what it lacks.  A viewer
telling fewer, as a phone does, is kept (see
`drover-task-remote-test-headings-third-peer')."
  (with-environment-variables (("DROVER_AGENT_ACCESS" "full") ("DROVER_AGENT_CAPS" "actions,bye,grant"))
    (drover-remote-test-with nil
      (setopt drover-remote-peers `(("agent" :dial t :local ,(drover-remote-test-start-agent dir))))
      (drover-remote-mode 1)
      (let ((peer (drover-remote--peer "agent")))
        (should (drover-remote-test-wait (lambda () (drover-remote--peer-error peer)) 20))
        (should (string-match-p "\\`agent runs an older drover, without .* more: update it there\\'"
                                (drover-remote--peer-error peer)))
        (drover-remote-test-settle 0.5)
        (should-not (eq (drover-remote--peer-state peer) 'open))
        (should-not (drover-remote-test-remote))))))

(ert-deftest drover-remote-test-restart-keeps-rows ()
  "A peer restarting its remote layer says so: its rows stay, it greets again, and a snapshot of its new epoch comes."
  (drover-remote-test-with nil
                           (drover-remote-test-connect (drover-remote-test-start-agent dir))
                           (drover-remote-test-command "sessions" :n 5)
                           (drover-remote-test-synced 5)
                           (let* ((peer (drover-remote--peer "agent"))
                                  (epoch (drover-remote--peer-epoch peer))
                                  (snapshots (plist-get (drover-remote-test-stats) :snapshots))
                                  (dimmed nil))
                             (drover-remote-test-command "restart")
                             (drover-remote-test-wait (lambda ()
                                                        (drover-changed-now)
                                                        (when (seq-some #'drover-session-stale (drover-remote-test-remote))
                                                          (setq dimmed t))
                                                        (and (not (equal (drover-remote--peer-epoch peer) epoch))
                                                             (eq (drover-remote--peer-state peer) 'open))))
                             (should-not (equal (drover-remote--peer-epoch peer) epoch))
                             (should (> (plist-get (drover-remote-test-stats) :snapshots) snapshots))
                             (should (memq 'bye (drover-remote-test-events)))
                             (should (string-match-p "restart" (seq-some (lambda (event) (and (eq (nth 1 event) 'bye) (nth 2 event)))
                                                                         (drover-remote--peer-history peer))))
                             (should-not dimmed)
                             (drover-remote-test-synced 5))))

(defun drover-remote-test--update-in-place (dir older)
  "Have the agent, started in DIR, update drover in place, and check it went so.
OLDER non-nil has the update find a state of other layouts (see
`drover-remote-agent--older').  The agent dials this host, which keeps
its sessions throughout: told it restarts, never closing it nor
dimming its sessions, then greeted under a new epoch and following its
changes.  The agent kept its remote layer on through the load, and
keeps one connection, its state's timers cancelled."
  ;; Longer than any machine takes to load the files, so that only a
  ;; restart taken for an end dims its sessions.
  (let ((drover-remote-peers '(("agent")))
        (drover-remote-grace 120))
    (drover-remote-mode 1)
    (let ((process-environment (cons (concat "DROVER_AGENT_DIAL=" spyglass-registration-file)
                                     process-environment)))
      (drover-remote-test-start-agent dir "agent" "viewer"))
    (let ((peer (drover-remote--peer "agent")))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
      (drover-remote-test-command "sessions" :n 4)
      (drover-remote-test-synced 4)
      (let ((epoch (drover-remote--peer-epoch peer))
            (closed nil) (dropped nil) (dimmed nil))
        (drover-remote-test-command "update" :older (if older t :false))
        (drover-remote-test-wait (lambda ()
                                   (drover-changed-now)
                                   (let ((sessions (drover-remote-test-remote)))
                                     (when (eq (drover-remote--peer-state peer) 'closed) (setq closed t))
                                     (when (length< sessions 4) (setq dropped t))
                                     (when (seq-some #'drover-session-stale sessions) (setq dimmed t)))
                                   (and (drover-remote--peer-epoch peer)
                                        (not (equal (drover-remote--peer-epoch peer) epoch))
                                        (eq (drover-remote--peer-state peer) 'open)))
                                 100)
        (should-not closed)
        (should-not dropped)
        (should-not dimmed)
        (should-not (equal (drover-remote--peer-epoch peer) epoch))
        (let ((byes (seq-filter (lambda (event) (eq (nth 1 event) 'bye)) (drover-remote--peer-history peer))))
          (should byes)
          (should (seq-every-p (lambda (event) (string-match-p "\\`said bye, restart: " (nth 2 event))) byes)))
        (let ((updated (drover-remote-test-wait (lambda ()
                                                  (let ((updated (drover-remote-test-command "updated")))
                                                    (and (not (plist-get updated :running)) updated))))))
          (should-not (plist-get updated :error))
          (should (> (plist-get updated :loaded) 1))
          (should (equal (plist-get updated :kept) ["drover-remote-mode"]))
          (should (equal (plist-get updated :off) []))
          ;; Its connection dialed anew, the one before closed; what the
          ;; state held cancelled.
          (should (= (plist-get updated :connections) 1))
          (should (= (plist-get updated :live) 1))
          (should (= (plist-get updated :sentinels) 0)))
        ;; It serves this host again.
        (drover-remote-test-command "change" :ids ["s1"] :title "After the update" :now t)
        (drover-remote-test-synced 4 (lambda (_) (equal (drover-session-title (drover-remote-test-session "s1"))
                                                        "After the update")))))))

(ert-deftest drover-remote-test-update-in-place ()
  "A peer loading drover's files anew, its remote layer on, restarts it in place: this host keeps its sessions."
  (drover-remote-test-with nil
    (drover-remote-test--update-in-place dir nil)))

(ert-deftest drover-remote-test-update-in-place-relayout ()
  "A peer loading drover's files anew over a state of other layouts stops that state as a restart, then starts anew.
Its peers are told it restarts, the connection it dialed closes, and the
timers it held are cancelled."
  (drover-remote-test-with nil
    (drover-remote-test--update-in-place dir t)))

(ert-deftest drover-remote-test-relayout-resubscribes ()
  "A peer whose remote layer starts anew on the same connection greets again: this host subscribes again, and gets its new epoch."
  (drover-remote-test-with (list (drover-test-session "v1"))
                           (drover-remote-test-connect (drover-remote-test-start-agent dir "agent" "viewer"))
                           (drover-remote-test-command "sessions" :n 4)
                           (drover-remote-test-synced 4)
                           (let* ((peer (drover-remote--peer "agent"))
                                  (connection (drover-remote--peer-connection peer))
                                  (epoch (drover-remote--peer-epoch peer)))
                             (drover-remote-test-command "relayout")
                             (drover-remote-test-wait (lambda () (and (drover-remote--peer-epoch peer)
                                                                      (not (equal (drover-remote--peer-epoch peer) epoch)))))
                             ;; The same connection, a new epoch, a snapshot of it.
                             (should (eq (drover-remote--peer-connection peer) connection))
                             (should-not (equal (drover-remote--peer-epoch peer) epoch))
                             (should (seq-some (lambda (event) (and (eq (nth 1 event) 'snapshot) (string-match-p "its epoch was" (nth 2 event))))
                                               (drover-remote--peer-history peer)))
                             ;; Changes keep coming, through it.
                             (drover-remote-test-command "change" :ids ["s1"] :title "After the restart" :now t)
                             (drover-remote-test-synced 4 (lambda (_) (equal (drover-session-title (drover-remote-test-session "s1"))
                                                                             "After the restart")))
                             ;; It subscribed to this host again too: it lists this host's session.
                             (drover-remote-test-wait (lambda () (= (length (plist-get (drover-remote-test-command "hosts") :remote)) 1)))
                             (should (= (length (plist-get (drover-remote-test-command "hosts") :remote)) 1)))))

(ert-deftest drover-remote-test-grace-then-dimmed ()
  "A peer whose own connection ends has a grace to dial again before its rows dim; quitting, they dim at once."
  (drover-remote-test-with nil
                           (let ((drover-remote-grace 1.5)
                                 (drover-remote-peers '(("agent"))))
                             (drover-remote-mode 1)
                             (let ((process-environment (cons (concat "DROVER_AGENT_DIAL=" spyglass-registration-file)
                                                              process-environment)))
                               (drover-remote-test-start-agent dir "agent" "viewer"))
                             (let ((peer (drover-remote--peer "agent")))
                               (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
                               (drover-remote-test-command "sessions" :n 3)
                               (drover-remote-test-synced 3)
                               ;; Back within the grace: never dimmed.
                               (let ((dimmed nil))
                                 (drover-remote-test-command "drop")
                                 (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 5)
                                 (drover-remote-test-wait (lambda ()
                                                            (when (drover-remote--peer-stale peer) (setq dimmed t))
                                                            (eq (drover-remote--peer-state peer) 'open)))
                                 (should (eq (drover-remote--peer-state peer) 'open))
                                 (should-not dimmed)
                                 (should (memq 'grace (drover-remote-test-events))))
                               ;; Away past it: dimmed, then fresh once back.
                               (drover-remote-test-command "drop" :away 4)
                               (drover-remote-test-wait (lambda () (drover-remote--peer-stale peer)) 5)
                               (should (drover-remote--peer-stale peer))
                               (drover-remote-test-wait (lambda () (and (eq (drover-remote--peer-state peer) 'open)
                                                                        (not (drover-remote--peer-stale peer))))
                                                        10)
                               (should-not (drover-remote--peer-stale peer))
                               ;; Quitting, it says so: dimmed at once, with no grace.
                               (drover-remote-test-command "quit")
                               (drover-remote-test-wait (lambda () (drover-remote--peer-stale peer)) 1)
                               (should (drover-remote--peer-stale peer))
                               (should (equal (car (drover-remote--peer-bye peer)) "quit"))))))

(ert-deftest drover-remote-test-restart-subscribes-once ()
  "This host restarting its remote layer, both hosts dialing, subscribes once: the greeting it asked for is no restart of the peer's."
  (drover-remote-test-with nil
    (let ((registration (let ((process-environment (cons (concat "DROVER_AGENT_DIAL=" spyglass-registration-file)
                                                         process-environment)))
                          (drover-remote-test-start-agent dir "agent" "viewer"))))
      (drover-remote-test-connect registration)
      (drover-remote-test-command "sessions" :n 3)
      (drover-remote-test-synced 3)
      ;; The agent's connection is kept, its name sorting first.
      (drover-remote-test-wait (lambda () (eq (plist-get (drover-remote-test-stats) :through) 'accepted)) 10)
      (should (eq (plist-get (drover-remote-test-stats) :through) 'accepted))
      (drover-remote-mode 1)
      (drover-remote-test-wait (lambda () (and (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)
                                               (drover-remote--peer-epoch (drover-remote--peer "agent"))))
                               10)
      (drover-remote-test-settle 1.0)
      (drover-remote-test-synced 3)
      (should-not (seq-some (lambda (event) (string-prefix-p "greeted again" (nth 2 event)))
                            (drover-remote--peer-history (drover-remote--peer "agent"))))
      ;; Subscribed once on the connection kept, and never again there.
      ;; That is the agent's, unless the agent found this host down and
      ;; stands by, as on Windows, which takes seconds to refuse a
      ;; connection.  The election may first keep this host's own, whose
      ;; greeting can come first, and subscribe there too before the
      ;; agent's wins.
      (let ((subscribed (seq-filter (lambda (event) (eq (nth 1 event) 'sub))
                                    (drover-remote--peer-history (drover-remote--peer "agent"))))
            (kept (if (eq (plist-get (drover-remote-test-stats) :through) 'accepted)
                      "kept the connection it dialed"
                    "kept the connection this host dialed")))
        (should-not (seq-some (lambda (event) (string-prefix-p "subscribed again" (nth 2 event))) subscribed))
        (should (= (apply #'+ (mapcar (lambda (event) (nth 3 event))
                                      (seq-filter (lambda (event)
                                                    (string-prefix-p kept (nth 2 event)))
                                                  subscribed)))
                   1))))))

;;;; Showing a session of a peer

(ert-deftest drover-remote-test-show-renders-markdown ()
  "A session of another host shows its last reply as OpenCode's buffers render Markdown, read only."
  (drover-remote-test-with nil
                           (let ((treesit-extra-load-path (cons (expand-file-name "~/.emacs.d/tree-sitter")
                                                                (bound-and-true-p treesit-extra-load-path))))
                             (skip-unless (drover-remote--markdown-ready-p))
                             (drover-remote-test-connect (drover-remote-test-start-agent dir))
                             (drover-remote-test-command "sessions" :n 3)
                             (drover-remote-test-synced 3)
                             (save-window-excursion
                               (with-current-buffer (drover-remote-show (drover-remote-test-session "s1"))
                                 (drover-remote-test-wait (lambda () (save-excursion (goto-char (point-min))
                                                                                     (search-forward "Prompt of s1" nil t))))
                                 (goto-char (point-min))
                                 (should (search-forward "Preview of s1" nil t))
                                 ;; A heading, its markup gone; bold; code fontified by its language.
                                 (should (memq 'markdown-ts-heading-1 (ensure-list (get-text-property (match-beginning 0) 'face))))
                                 (should-not (save-excursion (goto-char (point-min)) (search-forward "**" nil t)))
                                 (should (search-forward "bold" nil t))
                                 (should (memq 'markdown-ts-bold (ensure-list (get-text-property (match-beginning 0) 'face))))
                                 (should (search-forward "defun" nil t))
                                 (should (memq 'font-lock-keyword-face (ensure-list (get-text-property (match-beginning 0) 'face))))
                                 ;; Its status in its face, the labels dim, read only.
                                 (goto-char (point-min))
                                 (should (search-forward "Working" nil t))
                                 (should (eq (get-text-property (match-beginning 0) 'face) (opencode-session-status-face 'working)))
                                 (should buffer-read-only)
                                 (kill-buffer))))))

(ert-deftest drover-remote-test-tooltips-travel ()
  "Strings with faces keep their tooltips across hosts, bounded; tooltips made by functions stay home."
  (skip-unless (drover-remote-test--available-p))
  (let* ((agent (concat (propertize "plan" 'face 'bold 'help-echo (concat "Agent plan\n" (make-string 50000 ?x)))
                        (propertize "!" 'help-echo #'ignore)))
         (record (drover-session-create :backend 'opencode :id "s" :agent-display agent))
         (decoded (drover-remote-test--roundtrip record)))
    (should (equal (get-text-property 0 'face (drover-session-agent-display decoded)) 'bold))
    (should (string-prefix-p "Agent plan" (get-text-property 0 'help-echo (drover-session-agent-display decoded))))
    (should (< (length (get-text-property 0 'help-echo (drover-session-agent-display decoded))) 5000))
    (should-not (get-text-property 4 'help-echo (drover-session-agent-display decoded)))))

;;;; Terminals mirrored

(defun drover-remote-test--ptys-p ()
  "Return non-nil when processes may run in ptys, whose size `stty' reads."
  (not (memq system-type '(windows-nt ms-dos))))

(defun drover-remote-test-digest (buffer)
  "Return the MD5 of BUFFER's text, as the agent's terminal-state tells its own."
  (with-current-buffer buffer
    (secure-hash 'md5 (encode-coding-string (buffer-substring-no-properties (point-min) (point-max))
                                            'utf-8-unix t))))

(defun drover-remote-test-terminal (id)
  "Return what the agent tells of the terminal of its session ID, a plist."
  (drover-remote-test-command "terminal-state" :id id))

(defun drover-remote-test-shares ()
  "Return the agent's shares, as (ID VIEWERS)."
  (mapcar (lambda (share) (append share nil)) (plist-get (drover-remote-test-command "shares") :shares)))

(defun drover-remote-test-opened ()
  "Return the buffer of the selected window once it waits for no terminal.
Opening a session of the agent waits for nothing: a buffer waiting for
its terminal shows meanwhile, which the agent's answer replaces."
  (drover-remote-test-wait (lambda () (not (buffer-local-value 'drover-remote--opening (window-buffer)))))
  (window-buffer (selected-window)))

(defun drover-remote-test-open (id)
  "Open the agent's session ID here, as RET does, and return the buffer shown.
See `drover-remote-test-opened'."
  (drover-open (drover-remote-test-session id))
  (drover-remote-test-opened))

(defun drover-remote-test-live (mirror)
  "Wait until MIRROR, a buffer, is live, and check it is."
  (drover-remote-test-wait (lambda () (eq (spyglass-mirror-state mirror) 'live)))
  (should (eq (spyglass-mirror-state mirror) 'live)))

(defun drover-remote-test-shows (buffer text)
  "Wait until BUFFER holds TEXT, and check it does."
  (drover-remote-test-wait (lambda () (with-current-buffer buffer
                                        (save-excursion (goto-char (point-min)) (search-forward text nil t)))))
  (should (with-current-buffer buffer (save-excursion (goto-char (point-min)) (search-forward text nil t)))))

(defun drover-remote-test-report-size (mirror)
  "Report the size of the window showing MIRROR, as window changes would."
  (setf (spyglass--mirror-sent-size (buffer-local-value 'spyglass--mirror mirror)) nil)
  (spyglass--mirror-report-sizes))

(ert-deftest drover-remote-test-mirror-terminal ()
  "RET on a session whose terminal runs on its host mirrors it: typed here, echoed there, sized by this window, closed leaving it running."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (let ((process-environment (cons "DROVER_AGENT_UNSHARE=1" process-environment)))
      (drover-remote-test-start-full dir))
    (drover-remote-test-command "sessions" :n 2)
    (should (eq (plist-get (drover-remote-test-command "terminal" :id "s1") :pty) t))
    (drover-remote-test-synced 2)
    (save-window-excursion
      (delete-other-windows)
      (let ((mirror (drover-remote-test-open "s1")))
        (should (equal (buffer-local-value 'drover-remote--mirror-kind mirror) "terminal"))
        (drover-remote-test-live mirror)
        (should (string-match-p "Session s1@Agent" (spyglass--mirror-state-line
                                                     (buffer-local-value 'spyglass--mirror mirror))))
        ;; The menu's keys reach drover in a mirror: it forwards only the
        ;; keys it lists.
        (let ((map (make-sparse-keymap)))
          (keymap-set map "<f19>" #'drover-dispatch)
          (keymap-set map "C-'" #'drover-dispatch)
          (keymap-set map "s-'" #'drover-dispatch)
          (let ((global (current-global-map)))
            (unwind-protect
                (progn (set-keymap-parent map global)
                       (use-global-map map)
                       (with-current-buffer mirror
                         (dolist (key '("<f19>" "C-'" "s-'"))
                           (should (eq (key-binding (kbd key)) 'drover-dispatch)))))
              (use-global-map global))))
        ;; A session buffer: drover's keys act on the session there.
        (with-current-buffer mirror
          (should (equal (drover-session-id (drover-session-at-point)) '(fake . "s1"))))
        (should (eq (drover-session-buffer (drover-remote-test-session "s1")) mirror))
        ;; Shared with this host alone, under drover's name.
        (should (equal (mapcar #'car (drover-remote-test-shares)) '("drover/fake/s1")))
        ;; Typed here, echoed there, shown here.
        (spyglass-mirror-send-string "hello there" mirror)
        (spyglass-mirror-send-key "RET" mirror)
        (drover-remote-test-shows mirror "hello there")
        (should (string-search "hello there" (plist-get (drover-remote-test-terminal "s1") :text)))
        ;; Sized by the window showing it, as it changes.
        (drover-remote-test-report-size mirror)
        (let ((size (spyglass-window-cells (selected-window))))
          (drover-remote-test-wait (lambda () (equal (append (plist-get (drover-remote-test-terminal "s1") :size) nil)
                                                     (list (car size) (cdr size)))))
          (should (equal (append (plist-get (drover-remote-test-terminal "s1") :size) nil)
                         (list (car size) (cdr size)))))
        (split-window nil 8)
        (split-window nil 30 t)
        (drover-remote-test-report-size mirror)
        (let ((size (spyglass-window-cells (selected-window))))
          ;; Eight lines, its mode line one; no header line, the owner having none.
          (should (= (cdr size) 7))
          (drover-remote-test-wait (lambda () (equal (append (plist-get (drover-remote-test-terminal "s1") :size) nil)
                                                     (list (car size) (cdr size)))))
          (should (equal (append (plist-get (drover-remote-test-terminal "s1") :size) nil)
                         (list (car size) (cdr size)))))
        ;; RET again shows the same mirror.
        (should (eq (drover-remote-test-open "s1") mirror))
        ;; Fitted from the mirror, for the command fitting terminals.
        (should (memq #'drover-remote--fit-width claude-code-ide-reflow-fit-width-functions))
        (should (drover-remote--fit-width (get-buffer-window mirror)))
        (drover-remote-test-wait (lambda () (drover-remote-test-calls "fit-width")))
        (should (equal (drover-remote-test-calls "fit-width")
                       (list (list "fit-width" "s1" (window-max-chars-per-line (get-buffer-window mirror))))))
        (with-temp-buffer
          (save-window-excursion
            (switch-to-buffer (current-buffer))
            (should-not (drover-remote--fit-width (selected-window)))))
        ;; Closed here: the terminal runs on there, unshared a while later.
        (kill-buffer mirror)
        (drover-remote-test-wait (lambda () (null (drover-remote-test-shares))) 10)
        (should-not (drover-remote-test-shares))
        (should (eq (plist-get (drover-remote-test-terminal "s1") :process) t))
        (should-not (gethash '(fake . "s1") (drover-remote--peer-mirrors (drover-remote--peer "agent"))))))
    ;; An OpenCode session shows as its host tells it, saying why.
    (let ((session (drover-copy-record (drover-remote-test-session "s0"))))
      (setf (drover-session-origin session) 'opencode)
      (should (string-match-p "OpenCode" (drover-remote--why-no-mirror (drover-remote--peer "agent") session))))))

(ert-deftest drover-remote-test-mirror-shell ()
  "A shell mirrored takes text and submits it with RET, through the shell's own input."
  (skip-unless (executable-find "cat"))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s0" :kind "comint")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s0")))
        (should (equal (buffer-local-value 'drover-remote--mirror-kind mirror) "shell"))
        (drover-remote-test-live mirror)
        (spyglass-mirror-send-string "echo me" mirror)
        (spyglass-mirror-send-key "RET" mirror)
        (drover-remote-test-wait (lambda () (with-current-buffer mirror (>= (how-many "echo me" (point-min) (point-max)) 2))))
        (should (with-current-buffer mirror (>= (how-many "echo me" (point-min) (point-max)) 2)))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-shell-own-commands ()
  "A shell submitting through a command of its own, as agent-shell's, submits from its mirror; the cursor follows the input."
  (skip-unless (executable-find "cat"))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s0" :kind "agent-shell")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (delete-other-windows)
      (let ((mirror (drover-remote-test-open "s0")))
        (drover-remote-test-live mirror)
        ;; Read elsewhere here: typing brings point back to the input.
        (goto-char (point-min))
        (spyglass-mirror-send-string "confirmed it works" mirror)
        (drover-remote-test-shows mirror "Agent> confirmed it works")
        (drover-remote-test-wait (lambda () (eql (spyglass-mirror-owner-point mirror)
                                                 (with-current-buffer mirror (point-max)))))
        (should (eql (spyglass-mirror-owner-point mirror) (with-current-buffer mirror (point-max))))
        (should (= (window-point) (spyglass-mirror-owner-point mirror)))
        (should (= (plist-get (drover-remote-test-terminal "s0") :point)
                   (1+ (length "Agent> confirmed it works"))))
        ;; Edited at the cursor.
        (spyglass-mirror-send-key "<left>" mirror)
        (spyglass-mirror-send-key "DEL" mirror)
        (spyglass-mirror-send-string "K" mirror)
        (drover-remote-test-shows mirror "confirmed it worKs")
        ;; RET submits through the shell's own command, not comint's.
        (spyglass-mirror-send-key "RET" mirror)
        (drover-remote-test-wait (lambda () (> (length (plist-get (drover-remote-test-terminal "s0") :submitted)) 0)))
        (should (equal (plist-get (drover-remote-test-terminal "s0") :submitted) ["confirmed it worKs"]))
        ;; Its interrupt is drover's, without asking there.
        (spyglass-mirror-send-key "C-c" mirror)
        (drover-remote-test-wait (lambda () (drover-remote-test-calls "interrupt")))
        (should (equal (mapcar #'cadr (drover-remote-test-calls "interrupt")) '("s0")))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-closes-when-archived ()
  "Archiving a session whose shell this host mirrors closes the mirror, what was typed in it kept in the kill ring here."
  (skip-unless (executable-find "cat"))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 4)
    (drover-remote-test-command "terminal" :id "s0" :kind "agent-shell")
    (drover-remote-test-command "terminal" :id "s3" :kind "agent-shell")
    (drover-remote-test-synced 4)
    (save-window-excursion
      ;; Its terminal killed there, the session still listed: the mirror
      ;; stays, readable, saying why.
      (let ((mirror (drover-remote-test-open "s3")))
        (drover-remote-test-live mirror)
        (drover-remote-test-command "kill-terminal" :id "s3")
        (drover-remote-test-wait (lambda () (eq (spyglass-mirror-state mirror) 'closed)))
        (drover-remote-test-settle 0.5)
        (should (buffer-live-p mirror))
        (drover-remote-test-wait (lambda () (equal (spyglass-mirror-closed-reason mirror) "the terminal on agent was closed")))
        (should (equal (spyglass-mirror-closed-reason mirror) "the terminal on agent was closed"))
        (kill-buffer mirror))
      (let ((mirror (drover-remote-test-open "s0"))
            (kill-ring nil)
            (messages nil))
        (drover-remote-test-live mirror)
        ;; What the mirror's mode line tells of the session, as its
        ;; host tells it.
        (with-current-buffer mirror
          (let ((line (funcall spyglass-mirror-mode-line-function)))
            (should (string-match-p "Opus 5.5 high" line))
            (should (string-match-p "Idle" line)))
          ;; Shown in this Emacs's mode line, after the mode name, before
          ;; the mirror's state.
          (should-not (local-variable-p 'mode-line-format))
          (should (string-match-p "Opus 5.5 high.*@.* \\[live\\]"
                                  (spyglass--mirror-mode-line-process))))
        (spyglass-mirror-send-string "draft not sent" mirror)
        (drover-remote-test-wait (lambda () (string-search "draft not sent"
                                                           (plist-get (drover-remote-test-terminal "s0") :text))))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (when format-string (push (apply #'format format-string args) messages)))))
          (drover-archive (drover-remote-test-session "s0"))
          (drover-remote-test-wait (lambda () (and (not (buffer-live-p mirror)) kill-ring)) 10))
        (should-not (buffer-live-p mirror))
        (should (equal (car kill-ring) "draft not sent"))
        (should (seq-some (lambda (text) (string-match-p "the unsent input of Session s0 is in the kill ring" text))
                          messages))
        ;; Closed there too, its share gone.
        (should-not (drover-remote-test-shares))))))

(ert-deftest drover-remote-test-mirror-closes-when-archived-unheard ()
  "A mirror whose session was archived while the link was down closes once it is back; one whose terminal alone closed stays, saying why."
  (skip-unless (executable-find "cat"))
  (drover-remote-test-with nil
    (let ((drover-remote-backoff '(1.0 1.0)))
      (drover-remote-test-start-full dir)
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-command "terminal" :id "s0" :kind "agent-shell")
      (drover-remote-test-command "terminal" :id "s1" :kind "agent-shell")
      (drover-remote-test-synced 2)
      (save-window-excursion
        (let ((archived (drover-remote-test-open "s0"))
              (closed (drover-remote-test-open "s1")))
          (drover-remote-test-live archived)
          (drover-remote-test-live closed)
          ;; Unheard here: both terminals killed there, s0 no longer listed,
          ;; as archiving a session leaves it.
          (drover-remote-test-command "drop" :kill ["s0" "s1"] :remove ["s0"])
          (drover-remote-test-wait (lambda () (not (buffer-live-p archived))) 15)
          (should-not (buffer-live-p archived))
          (drover-remote-test-wait (lambda () (equal (spyglass-mirror-closed-reason closed)
                                                     "the terminal on agent was closed"))
                                   10)
          (should (buffer-live-p closed))
          (should (equal (spyglass-mirror-closed-reason closed) "the terminal on agent was closed"))
          (kill-buffer closed))))))

(ert-deftest drover-remote-test-mirror-kept-until-sessions-known ()
  "A closed mirror whose session is not listed stays while its peer's sessions are not known, as after it closed for good."
  (skip-unless (drover-remote-test--available-p))
  (let ((peer (drover-remote--peer-make :name "core" :state 'open :records (make-hash-table :test #'equal)))
        (buffer (generate-new-buffer "*Session s0@core*")))
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (spyglass-mirror-mode)
            (setq spyglass--mirror (spyglass--make-mirror :state 'closed :reason "no such share")))
          (drover-remote--close-archived-mirror peer '(fake . "s0") buffer)
          (should (buffer-live-p buffer))
          ;; Its sessions told, the session not among them.
          (setf (drover-remote--peer-epoch peer) "e1")
          (drover-remote--close-archived-mirror peer '(fake . "s0") buffer)
          (should-not (buffer-live-p buffer)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(ert-deftest drover-remote-test-mirror-buffers-by-mode ()
  "Mirrors are told by their mode first, then by what they show."
  (skip-unless (drover-remote-test--available-p))
  (let ((buffers nil))
    (cl-flet ((make (name mode kind)
                (let ((buffer (generate-new-buffer name)))
                  (push buffer buffers)
                  (with-current-buffer buffer
                    (funcall mode)
                    (setq-local spyglass--mirror (spyglass--make-mirror :state 'closed :reason "no such share"))
                    (setq-local drover-remote--shown (cons "core" '(fake . "s0")))
                    (when kind
                      (setq-local drover-remote--mirror-kind kind)))
                  buffer)))
      (unwind-protect
          (let ((mirror (make "*Session s0@core*" #'spyglass-mirror-mode "terminal")))
            (make "*not a mirror*" #'fundamental-mode "terminal")
            (make "*mirroring nothing*" #'spyglass-mirror-mode nil)
            (should (equal (drover-remote--mirror-buffers "core" '(fake . "s0")) (list mirror)))
            (should-not (drover-remote--mirror-buffers "core" '(fake . "s1")))
            (should-not (drover-remote--mirror-buffers "agent" '(fake . "s0"))))
        (mapc #'kill-buffer buffers)))))

(defun drover-remote-test-mirrors-of (id)
  "Return the buffers here mirroring the agent's session ID."
  (drover-remote--mirror-buffers "agent" (cons 'fake id)))

(defun drover-remote-test-types (mirror text)
  "Type TEXT and RET in MIRROR, and wait until it shows TEXT echoed."
  (spyglass-mirror-send-string text mirror)
  (spyglass-mirror-send-key "RET" mirror)
  (drover-remote-test-shows mirror text))

(ert-deftest drover-remote-test-mirror-survives-owner-reload ()
  "Its owner reloading spyglass and the remote layer, restarting it or making it anew, a mirror goes on in its buffer."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s1")))
        (drover-remote-test-live mirror)
        ;; Files loaded anew, the state made anew without stopping.
        (drover-remote-test-command "reload" :relayout t)
        (drover-remote-test-settle 1.5)
        (drover-remote-test-live mirror)
        (drover-remote-test-types mirror "after a reload")
        (should (equal (mapcar #'car (drover-remote-test-shares)) '("drover/fake/s1")))
        ;; The remote layer restarted: its terminals stay shared.
        (drover-remote-test-command "restart")
        (drover-remote-test-wait (lambda () (memq 'bye (drover-remote-test-events))))
        (drover-remote-test-wait (lambda () (and (eq (spyglass-mirror-state mirror) 'live)
                                                 (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
                                 20)
        (drover-remote-test-live mirror)
        (drover-remote-test-types mirror "after a restart")
        (should (equal (drover-remote-test-mirrors-of "s1") (list mirror)))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-reshared-when-share-lost ()
  "A share gone there, its session running on, is asked for again: the mirror goes on in its buffer, never a second one."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s1")))
        (drover-remote-test-live mirror)
        (drover-remote-test-command "unshare" :id "drover/fake/s1")
        (drover-remote-test-wait (lambda () (eq (spyglass-mirror-state mirror) 'closed)) 5)
        (drover-remote-test-wait (lambda () (eq (spyglass-mirror-state mirror) 'live)) 10)
        (drover-remote-test-live mirror)
        (drover-remote-test-types mirror "shared again")
        ;; This host's remote layer made anew: it knows the mirror still,
        ;; and RET shows it rather than a second buffer.
        (drover-remote-test-made-anew)
        (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)) 20)
        (drover-remote-test-synced 2)
        (should (eq (drover-remote-test-open "s1") mirror))
        (should (equal (drover-remote-test-mirrors-of "s1") (list mirror)))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-asked-again-once-reconnected ()
  "A mirror whose every attempt to open anew failed is asked for again on the next connection."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let* ((mirror (drover-remote-test-open "s1"))
             (request (symbol-function 'drover-remote--request))
             (silent t)
             (asked 0)
             (drover-remote--reopen-delays '(0.05 0.05 0.05)))
        (drover-remote-test-live mirror)
        (cl-letf (((symbol-function 'drover-remote--request)
                   (lambda (peer message callback &rest rest)
                     (if (not (and silent (equal (plist-get message :op) "mirror")))
                         (apply request peer message callback rest)
                       (cl-incf asked)
                       (funcall callback nil "no answer in time")))))
          (drover-remote-test-command "unshare" :id "drover/fake/s1")
          (drover-remote-test-wait
           (lambda () (string-search "did not share its terminal again"
                                     (or (spyglass-mirror-closed-reason mirror) "")))
           5)
          (should (= asked 3))
          ;; It gave up: nothing more is asked on this connection.
          (drover-remote-test-settle 0.5)
          (should (= asked 3))
          (should (eq (spyglass-mirror-state mirror) 'closed))
          (setq silent nil)
          (spyglass-connection-drop-stream
           (drover-remote--peer-connection (drover-remote--peer "agent")))
          (drover-remote-test-wait (lambda () (eq (spyglass-mirror-state mirror) 'live)) 10)
          (drover-remote-test-live mirror)
          (drover-remote-test-types mirror "connected again")
          (should (equal (drover-remote-test-mirrors-of "s1") (list mirror))))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-duplicates-closed ()
  "A second mirror buffer of a session, closed, left by a remote layer before this one, goes; the live one stays."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (let* ((mirror (save-window-excursion (drover-remote-test-open "s1")))
           (stale (generate-new-buffer "*Session s1@Agent*")))
      (drover-remote-test-live mirror)
      ;; A mirror of the same session, closed, as one of yesterday's.
      (with-current-buffer stale
        (spyglass-mirror-mode)
        (setq spyglass--mirror (spyglass--make-mirror :state 'closed :reason "no such share"
                                                      :connection-ref (spyglass--ref (spyglass-mirror-connection mirror))))
        (setq-local drover-remote--shown (cons "agent" '(fake . "s1")))
        (setq-local drover-remote--mirror-kind "terminal"))
      (should (= (length (drover-remote-test-mirrors-of "s1")) 2))
      (drover-remote-test-made-anew)
      (should-not (buffer-live-p stale))
      (should (equal (drover-remote-test-mirrors-of "s1") (list mirror)))
      (kill-buffer mirror))))

(ert-deftest drover-remote-test-send-a-command ()
  "A prompt sent to another host's session that begins with a command of it runs the command there.
Its host knows its commands and runs them: the text goes as it is, and
what is no command there is a prompt there."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "change" :ids ["s0" "s1"] :status "idle" :now t)
    (drover-remote-test-command "commands" :names ["review" "threads"])
    (drover-remote-test-synced 2 (lambda (session) (eq (drover-session-status session) 'idle)))
    (let ((session (drover-remote-test-session "s1")))
      ;; As drover's prompt sends: the proxy's :send.
      (funcall (drover-backend-property 'remote:agent :send) session "/review HEAD~1" nil)
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "command")))
      (should (equal (drover-remote-test-calls "command") '(("command" "s1" "review HEAD~1"))))
      (should-not (drover-remote-test-calls "send"))
      ;; As an agent, a schedule or a phone submits: answered once its host took it.
      (let ((submitted nil))
        (drover-backend-call session :submit "/threads" (lambda (&rest _) (setq submitted t))
                             (lambda (message &rest _) (setq submitted message)))
        (drover-remote-test-wait (lambda () submitted))
        (should (eq submitted t))
        (should (equal (car (last (drover-remote-test-calls "command"))) '("command" "s1" "threads "))))
      ;; No command of that host's session: a prompt there, as written.
      (funcall (drover-backend-property 'remote:agent :send) session "/nosuch thing" nil)
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
      (should (equal (drover-remote-test-calls "send") '(("send" "s1" "/nosuch thing"))))
      (should (length= (drover-remote-test-calls "command") 2)))))

(ert-deftest drover-remote-test-send-attachments ()
  "The files of a prompt's attachments go to another host's session, kept there.
Named in the text for a backend taking none, its own attachments for
one taking them; an attachment of no file of this host goes as text,
said so, and files of no proper name are refused there."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "change" :ids ["s0" "s1"] :status "idle" :now t)
    (drover-remote-test-synced 2 (lambda (session) (eq (drover-session-status session) 'idle)))
    (let* ((notes (expand-file-name "notes.txt" dir))
           (session (drover-remote-test-session "s1"))
           (warned nil)
           (attachments (list (cons 'clip (list :file notes))
                              (cons 'clip (list :name "a/b:c.bin" :data (unibyte-string 0 255 10)))
                              (cons 'clip (list :agent "explore")))))
      (write-region "Capybaras swim\n" nil notes nil 'silent)
      (drover-test-register-simple 'clip nil
                                   :attachment-file (lambda (data)
                                                      (cond ((plist-get data :file)
                                                             (list :name "notes.txt" :file (plist-get data :file)))
                                                            ((plist-get data :data) data))))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format-string &rest args) (push (apply #'format format-string args) warned))))
        (should (drover-prompt--deliver session nil "Read these" nil attachments))
        (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")))
        ;; The one of no file went as text, told once.
        (should (equal warned '("1 attachment went to Session s1 as text only: no file of this host, or past 16 files or 8 MB"))))
      (pcase-let ((`(,_ ,_ ,text) (car (drover-remote-test-calls "send"))))
        (should (string-prefix-p "Read these\n\nFiles attached to this prompt:\n" text))
        (let ((files (let ((start 0) (found nil))
                       (while (string-match "^- `\\(.*\\)`$" text start)
                         (push (match-string 1 text) found)
                         (setq start (match-end 0)))
                       (nreverse found))))
          (should (equal (mapcar #'file-name-nondirectory files) '("notes.txt" "b_c.bin")))
          (should (string-search "remote-attachments/viewer/" (car files)))
          (should (equal (with-temp-buffer (insert-file-contents (car files)) (buffer-string)) "Capybaras swim\n"))
          (should (equal (with-temp-buffer
                           (set-buffer-multibyte nil)
                           (insert-file-contents-literally (cadr files))
                           (buffer-string))
                         (unibyte-string 0 255 10)))))
      ;; A backend taking files has them as its own attachments, the text as written.
      (drover-remote-test-command "attaching" :on t)
      (drover-prompt--deliver session nil "Again" nil (list (car attachments)))
      (drover-remote-test-wait (lambda () (length= (drover-remote-test-calls "send") 2)))
      (pcase-let ((`(,_ ,_ ,text ,files) (cadr (drover-remote-test-calls "send"))))
        (should (equal text "Again"))
        (should (equal (mapcar #'file-name-nondirectory (append files nil)) '("notes.txt"))))
      ;; What does not name a file of one component is refused there.
      (let ((outcome nil))
        (drover-remote--act "agent" "send" session (list :text "Bad" :files [["../up.txt" "eA=="]])
                            (lambda (&rest _) (setq outcome t)) (lambda (why) (setq outcome why)))
        (drover-remote-test-wait (lambda () outcome))
        (should (equal outcome "agent: a file of no name, or of a name taken"))))))

(ert-deftest drover-remote-test-startable ()
  "A host offers its peers the new sessions it can start: its backends' own, its user's choices.
The standard `drover-prompt-new-targets' names every front end drover
knows: a host whose user never set it offers only what its backends
registered start, the fake one's too."
  (skip-unless (drover-remote-test--available-p))
  (drover-test-with-backend nil
    (drover-test-register-simple 'starter nil :create #'ignore :engines '(fake other))
    (drover-test-register-simple 'viewer-only nil :engines '(fake))
    (let ((drover-remote--located (make-hash-table :test #'eq))
          (labels (lambda () (mapcar (lambda (target) (list (plist-get target :backend) (plist-get target :engine)))
                                     (drover-remote--startable)))))
      ;; The standard value: features installed here, OpenCode's among them, are not offered.
      (let ((drover-prompt-new-targets (eval (car (get 'drover-prompt-new-targets 'standard-value)) t)))
        (should (locate-library "opencode"))
        (should (equal (funcall labels) '((starter fake) (starter other) (fake fake)))))
      ;; The user's choice: its order first, an installed front end not registered offered, one
      ;; registered for what it starts alone.
      (let ((drover-prompt-new-targets '((:backend starter :engine other :label "Other first")
                                         (:backend opencode :engine opencode :feature opencode :label "OpenCode")
                                         (:backend viewer-only :engine fake :label "Starts nothing")
                                         (:backend starter :engine nope :label "Runs no such engine")
                                         (:backend gone :engine fake :feature no-such-feature-here :label "Gone"))))
        (should (equal (funcall labels) '((starter other) (opencode opencode) (starter fake) (fake fake))))))))

(ert-deftest drover-remote-test-new-with-attachments ()
  "A session started on another host with a prompt gets the files of its attachments there."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let* ((notes (expand-file-name "notes.txt" dir))
           (work (drover-remote-test-mkdir "work"))
           (target (drover-remote-test-target 'fake)))
      (write-region "Capybaras dive\n" nil notes nil 'silent)
      (drover-test-register-simple 'clip nil
                                   :attachment-file (lambda (data) (list :name "notes.txt" :file (plist-get data :file))))
      (should (plist-get (drover-remote-start "agent" target work "Start here"
                                              (list :attachments (list (cons 'clip (list :file notes))))
                                              #'ignore)
                         :key))
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "prompt")))
      (pcase-let ((`(,_ ,_ ,text) (car (drover-remote-test-calls "prompt"))))
        (should (string-prefix-p "Start here\n\nFiles attached to this prompt:\n- `" text))
        (should (string-match "- `\\(.*\\)`" text))
        (should (equal (with-temp-buffer (insert-file-contents (match-string 1 text)) (buffer-string))
                       "Capybaras dive\n"))))))

(ert-deftest drover-remote-test-new-with-a-command ()
  "A session started on another host with a prompt that begins with a command runs it there first."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "commands" :names ["review"])
    (let* ((work (drover-remote-test-mkdir "work"))
           (target (drover-remote-test-target 'fake))
           (result (drover-remote-start "agent" target work "/review main" nil #'ignore)))
      (should (equal (plist-get result :key) '(fake . "new1")))
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "command")))
      (should (equal (drover-remote-test-calls "command") '(("command" "new1" "review main"))))
      (should-not (drover-remote-test-calls "prompt")))))

(ert-deftest drover-remote-test-send-to-a-turn-running ()
  "A prompt sent to another host's session whose turn runs goes at once, as one sent there does."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir "DROVER_AGENT_LINKABLE=1")
    (drover-remote-test-command "sessions" :n 3)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 3)
    (let ((session (drover-remote-test-session "s1"))
          (messages nil))
      (should (eq (drover-session-status session) 'working))
      ;; Offered to the prompt, though sessions telling no activity
      ;; outnumber the limit: they come after it.
      (drover-remote-test-command "change" :ids ["s0" "s2"] :untimed t :now t)
      (drover-remote-test-wait (lambda () (null (drover-session-since (drover-remote-test-session "s2")))))
      (let ((drover-prompt-remote-limit 1))
        (should (equal (mapcar (lambda (entry) (drover-session-id (car entry)))
                               (seq-filter (lambda (entry) (drover-session-host (car entry)))
                                           (drover-prompt--target-sessions)))
                       '((fake . "s1")))))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (when format-string (push (apply #'format format-string args) messages)))))
        (funcall (drover-backend-property 'remote:agent :send) session "during the turn, please" nil)
        (drover-remote-test-wait (lambda () (seq-some (lambda (text) (string-match-p "took the prompt" text)) messages)))
        (should (member "Session s1 took the prompt" messages))
        ;; Its front end has it, the turn still running: nothing waits in that host's queue.
        (should (equal (nth 2 (car (drover-remote-test-calls "send"))) "during the turn, please"))
        (should (eq (drover-session-status (drover-remote-test-session "s1")) 'working))
        (drover-remote-test-settle 0.5)
        (should-not (seq-some (lambda (text) (string-match-p "queued" text)) messages))
        (should (length= (drover-remote-test-calls "send") 1))))))

(ert-deftest drover-remote-test-send-to-a-draft ()
  "A prompt sent to another host's session whose buffer cannot take it waits there, queued.
It goes once the buffer can take it: never lost, said so once."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    ;; Its conversations linked, as a terminal's of Claude Code are: the
    ;; queue there names them.
    (drover-remote-test-start-full dir "DROVER_AGENT_LINKABLE=1")
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-command "blocker" :id "s1" :why "a draft is in its input")
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s1"))
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (when format-string (push (apply #'format format-string args) messages)))))
        (funcall (drover-backend-property 'remote:agent :send) session "after the draft, please" nil)
        (drover-remote-test-wait (lambda () (seq-some (lambda (text) (string-match-p "queued the prompt" text)) messages)))
        (should (seq-some (lambda (text)
                            (string-search "on agent queued the prompt: it cannot take a prompt now (a draft is in its input): the prompt goes once it can"
                                           text))
                          messages))
        ;; Said once: neither taken, nor told again in a note.
        (drover-remote-test-settle 0.5)
        (should-not (seq-some (lambda (text) (string-match-p "took the prompt\\|queued there" text)) messages))
        ;; Not sent over the draft.
        (should-not (drover-remote-test-calls "send"))
        ;; The draft gone there: delivered from that host's queue.
        (drover-remote-test-command "blocker" :id "s1")
        (drover-remote-test-wait (lambda () (drover-remote-test-calls "send")) 20)
        (should (equal (nth 2 (car (drover-remote-test-calls "send"))) "after the draft, please"))))))

(ert-deftest drover-remote-test-send-to-a-draft-unlinked ()
  "A prompt for another host's session that cannot take it, its conversation not known yet, is refused.
The owner says why, and the prompt is kept here."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-command "blocker" :id "s1" :why "a draft is in its input")
    (drover-remote-test-synced 2)
    (let ((session (drover-remote-test-session "s1"))
          (kill-ring nil)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (when format-string (push (apply #'format format-string args) messages)))))
        (drover-prompt-send-to session "not over the draft")
        (drover-remote-test-wait (lambda () (seq-some (lambda (text) (string-match-p "did not take the prompt" text)) messages)))
        (should (seq-some (lambda (text)
                            (string-match-p "a draft is in its input, and its conversation is not known yet to queue the prompt; it is in the kill ring"
                                            text))
                          messages))
        (should (equal (car kill-ring) "not over the draft"))
        (should-not (drover-remote-test-calls "send"))))))

(ert-deftest drover-remote-test-send-hands-off-once-taken ()
  "A prompt sent to another host's session hands it its turn once taken there.
Sent while it waits on a request of the user's, which the prompt waits
behind, it hands it nothing, said so; refused, nothing either."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir "DROVER_AGENT_LINKABLE=1")
    (drover-remote-test-command "sessions" :n 4)
    (drover-remote-test-synced 4)
    (should (eq (drover-session-status (drover-remote-test-session "s3")) 'waiting))
    (should (eq (drover-session-status (drover-remote-test-session "s2")) 'done))
    (let* ((told nil)
           (messages nil)
           (drover--handed-off nil)
           (drover--handed-off-timer nil)
           (drover-handed-off-functions
            (list (lambda (session _buffers how _origin) (push (list (cdr (drover-session-id session)) how) told)))))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (when format-string (push (apply #'format format-string args) messages)))))
        (dolist (id '("s3" "s2"))
          (let ((session (drover-remote-test-session id)))
            ;; As the prompt sends: the backend's :send, then the handoff noted.
            (funcall (drover-backend-property 'remote:agent :send) session "Go on" nil)
            (drover-note-handed-off session 'prompt 'drover)))
        ;; Held until the owner answers, which no reply read yet tells.
        (should-not told)
        (drover-remote-test-wait (lambda () told))
        (drover-remote-test-wait (lambda () (seq-some (lambda (text) (string-match-p "waits on a request" text))
                                                      messages)))
        (drover-remote-test-settle 0.5)
        (should (equal told '(("s2" prompt))))
        ;; Refused: nothing handed.
        (setq told nil)
        (let ((drover-remote-prompt-limit 3)
              (session (drover-remote-test-session "s0")))
          (funcall (drover-backend-property 'remote:agent :send) session "Too long" nil)
          (drover-note-handed-off session 'prompt 'drover))
        (drover-remote-test-settle 0.3)
        (should-not told)))))

(ert-deftest drover-remote-test-mirror-hands-off ()
  "A turn the user hands a session typing in its mirror is told here, not on its host.
The host knows the input came from this host's mirror, and sends the
handoff here, where the mirror goes as the session's buffer."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-command "hands-on-ret" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (delete-other-windows)
      (let* ((mirror (drover-remote-test-open "s1"))
             (told nil)
             (drover--handed-off nil)
             (drover--handed-off-timer nil)
             (drover-handed-off-functions
              (list (lambda (session buffers how origin)
                      (push (list (cdr (drover-session-id session)) how origin (and (memq mirror buffers) t))
                            told)))))
        (drover-remote-test-live mirror)
        (spyglass-mirror-send-string "go on" mirror)
        (spyglass-mirror-send-key "RET" mirror)
        (drover-remote-test-wait (lambda () told))
        (should (equal told '(("s1" prompt front-end t))))
        ;; There, typed by this host, and told of nowhere but here.
        (drover-remote-test-settle 0.3)
        (should (equal (plist-get (drover-remote-test-command "handed") :handed)
                       (vector (vector "typed" drover-host "s1"))))
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-agent-shell-keys ()
  "A real agent-shell's keys, as a peer's mirror runs them: its submit, its override, drover's interrupt."
  (skip-unless (and (drover-remote-test--available-p) (require 'agent-shell nil t)))
  (with-temp-buffer
    (agent-shell-mode)
    (drover-remote--shell-keys (current-buffer))
    (should (eq (cdr (assoc "RET" spyglass-key-commands)) 'agent-shell-submit))
    (should (eq (cdr (assoc "<return>" spyglass-key-commands)) 'agent-shell-submit))
    (should (eq (cdr (assoc "M-RET" spyglass-key-commands)) 'agent-shell-submit-override))
    (should (eq (cdr (assoc "C-c" spyglass-key-commands)) 'drover-remote--shell-interrupt))
    ;; Never a command of its, as TAB moving between items, for a key not listed.
    (should-not (assoc "TAB" spyglass-key-commands))
    ;; The arrows recall the history, whatever M-p is bound to there.
    (should-not (assoc "<up>" spyglass-key-commands))))

(ert-deftest drover-remote-test-share-input-asks-nothing ()
  "A peer's input runs asking nothing here: a command it runs that would ask fails instead."
  (skip-unless (drover-remote-test--available-p))
  (with-temp-buffer
    (let ((use-dialog-box t))
      (setq-local spyglass-input-function
                  (lambda (_kind _value)
                    (should-not use-dialog-box)
                    (y-or-n-p "Shell is pending user action.  Steer anyway? ")))
      (should-error (drover-remote--share-input "key" "RET") :type 'inhibited-interaction))))

(ert-deftest drover-remote-test-frozen-peer-holds-no-command ()
  "A peer frozen, as by a question in a dialog box, holds no command here.
Opening its session shows at once a buffer waiting for its terminal; a
command waiting for its answer gives up as it falls silent; the
connection dropped, the waiting buffer gives way to the session as last
told, saying why.  How soon it gives up is counted in the time this
Emacs ran (see `drover-remote-test-ran')."
  (drover-remote-test-with nil
    (setq drover-remote-heartbeat drover-remote-test-quick-heartbeat)
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let* ((peer (drover-remote--peer "agent"))
           (label (drover-remote--label peer)))
      (save-window-excursion
        (delete-other-windows)
        (drover-remote-test-frozen dir
          (let ((start (float-time)))
            (drover-open (drover-remote-test-session "s1"))
            (should (< (- (float-time) start) 0.5))
            (let ((waiting (window-buffer)))
              (should (equal (buffer-local-value 'drover-remote--opening waiting) '("agent" fake . "s1")))
              (should (string-match-p (format "Waiting for %s to share the terminal" label)
                                      (with-current-buffer waiting (buffer-string))))
              ;; Opened again meanwhile, the same buffer waits.
              (switch-to-buffer "*scratch*")
              (drover-open (drover-remote-test-session "s1"))
              (should (eq (window-buffer) waiting))
              (pcase-let ((`(,ran ,reply ,error)
                           (drover-remote-test-ran
                            (lambda () (drover-remote--wait peer (list :op "ls" :directory dir) 30)))))
                (should-not reply)
                (should (string-match-p (format "%s has not been heard from" label) error))
                ;; Silent twice its heartbeat interval, 1 s here.
                (should (< ran 3)))
              (drover-remote-test-wait (lambda () (not (buffer-live-p waiting))) 15)
              (should-not (buffer-live-p waiting))
              (with-current-buffer (window-buffer)
                (should (derived-mode-p 'drover-remote-session-mode))
                (should (string-match-p "Its terminal did not open" (buffer-string)))))))))
    (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)) 30)))

(ert-deftest drover-remote-test-wait-after-a-long-command ()
  "A command waiting for a peer after its own work kept Emacs finds the peer's answer.
Past twice the heartbeat's interval without reading, the peer's
frames waited unread, and the wait gave up at once, the peer not heard
from: its silence counted the time this Emacs could not hear it."
  (drover-remote-test-with nil
    (setq drover-remote-heartbeat drover-remote-test-quick-heartbeat)
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 1)
    (drover-remote-test-synced 1)
    (let ((peer (drover-remote--peer "agent")))
      ;; The command's own work: three intervals, within the timeout.
      (let ((end (+ (float-time) 3)))
        (while (< (float-time) end)))
      (should (> (- (float-time) (spyglass-connection-last-recv (drover-remote--peer-connection peer)))
                 (* 2 (car drover-remote-test-quick-heartbeat))))
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "opts" :key ["fake" "s0"]) 10)))
        (should-not error)
        (should (equal (plist-get reply :e) "fake")))
      (should (eq (drover-remote--peer-state peer) 'open)))))

(ert-deftest drover-remote-test-mirror-resumes-conversation ()
  "A conversation without a terminal is resumed there, out of its windows, then mirrored here; once."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((windows (plist-get (drover-remote-test-command "windows") :windows)))
      (save-window-excursion
        (let ((mirror (drover-remote-test-open "s0")))
          (should (equal (buffer-local-value 'drover-remote--mirror-kind mirror) "terminal"))
          (drover-remote-test-live mirror)
          (should (equal (mapcar #'cadr (drover-remote-test-calls "open")) '("s0")))
          ;; Its front end displayed it, as resuming does; no window took it.
          (should (equal (plist-get (drover-remote-test-command "windows") :windows) windows))
          (spyglass-mirror-send-string "resumed" mirror)
          (spyglass-mirror-send-key "RET" mirror)
          (drover-remote-test-shows mirror "resumed")
          (kill-buffer mirror)
          ;; Opened again: mirrored, not resumed twice.
          (let ((again (drover-remote-test-open "s0")))
            (drover-remote-test-live again)
            (should (= (length (drover-remote-test-calls "open")) 1))
            (kill-buffer again)))))))

(ert-deftest drover-remote-test-mirror-survives-a-drop ()
  "A mirror whose stream breaks resumes as it comes back, what the terminal wrote meanwhile shown."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (let ((drover-remote-backoff '(1.0 1.0)))
      (drover-remote-test-start-full dir)
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-command "terminal" :id "s1")
      (drover-remote-test-synced 2)
      (save-window-excursion
        (let ((mirror (drover-remote-test-open "s1"))
              (peer (drover-remote--peer "agent")))
          (drover-remote-test-live mirror)
          (drover-remote-test-command "emit" :id "s1" :text "written during the outage\n" :delay 0.4)
          (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
          (should (eq (spyglass-mirror-state mirror) 'reconnecting))
          (drover-remote-test-live mirror)
          (drover-remote-test-shows mirror "written during the outage")
          (should (>= (plist-get (spyglass-mirror-stats mirror) :resumes) 1))
          ;; Still typed into.
          (spyglass-mirror-send-string "after" mirror)
          (spyglass-mirror-send-key "RET" mirror)
          (drover-remote-test-shows mirror "after")
          (kill-buffer mirror))))))

(ert-deftest drover-remote-test-mirror-kept-through-restart ()
  "A peer restarting its remote layer keeps its terminals shared: the mirror goes on in its buffer."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s1")))
        (drover-remote-test-live mirror)
        (drover-remote-test-command "restart")
        (drover-remote-test-wait (lambda () (memq 'bye (drover-remote-test-events))))
        (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)) 20)
        (should (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open))
        (drover-remote-test-live mirror)
        ;; Its share kept there: never closed, so never opened anew.
        (should-not (seq-some (lambda (event)
                                (and (eq (nth 1 event) 'mirror)
                                     (string-prefix-p "the mirror of" (nth 2 event))))
                              (drover-remote--peer-history (drover-remote--peer "agent"))))
        (should (eq (window-buffer (selected-window)) mirror))
        (should (eq (gethash '(fake . "s1") (drover-remote--peer-mirrors (drover-remote--peer "agent"))) mirror))
        (spyglass-mirror-send-string "again" mirror)
        (spyglass-mirror-send-key "RET" mirror)
        (drover-remote-test-shows mirror "again")
        (kill-buffer mirror)))))

(ert-deftest drover-remote-test-mirror-read-only ()
  "A host granting read access lets this one watch its terminals, not type, nor resume."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-command "emit" :id "s1" :text "visible\n")
    (drover-remote-test-synced 2)
    (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) 'read)))
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s1")))
        (drover-remote-test-live mirror)
        (drover-remote-test-shows mirror "visible")
        (drover-remote-test-wait (lambda () (eq (plist-get (spyglass--mirror-meta (buffer-local-value 'spyglass--mirror mirror)) :in)
                                                :false)))
        (should (string-match-p "read-only" (cadr (should-error (spyglass-mirror-send-string "x" mirror)
                                                                 :type 'user-error))))
        ;; Sent anyway, past this host's check: refused there.
        (spyglass--send (drover-remote--peer-connection (drover-remote--peer "agent"))
                        (list :t "in" :sub (spyglass--mirror-id (buffer-local-value 'spyglass--mirror mirror))
                              :k "s" :v "typed anyway"))
        (drover-remote-test-settle 0.5)
        (should-not (string-search "typed anyway" (plist-get (drover-remote-test-terminal "s1") :text)))
        (kill-buffer mirror))
      ;; Without a terminal there, nothing is resumed: its view, saying why.
      (let ((view (drover-remote-test-open "s0")))
        (should (eq (buffer-local-value 'major-mode view) 'drover-remote-session-mode))
        (should (string-match-p "read access" (buffer-local-value 'drover-remote--note view)))
        (should-not (drover-remote-test-calls "open"))
        (kill-buffer view)))))

(ert-deftest drover-remote-test-mirror-fast-output ()
  "A terminal writing fast reaches its mirror whole, the mirror never keeping Emacs long.
Garbage collections are the whole Emacs's, not the mirror's: the longest
a timer waits leaves out those made meanwhile.  Kept is the time Emacs
ran between two ticks of a timer, not the time that passed: with every
processor busy, as when the tests run eight at once, the system leaves
Emacs waiting hundreds of milliseconds at a time, reading nothing and
running nothing: nearly a second passed between two ticks while Emacs
ran less than 16 ms.  The time Emacs ran is its process's processor
time, which counts its other threads too: no more of it than passed."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (save-window-excursion
      (let ((mirror (drover-remote-test-open "s1"))
            (last (float-time))
            (ran (float-time (get-internal-run-time)))
            (collected gc-elapsed)
            (worst 0.0)
            (longest 0.0)
            (start nil)
            (collecting nil)
            (ticker nil))
        (drover-remote-test-live mirror)
        (setq ticker (run-with-timer 0.005 0.005 (lambda ()
                                                    (let ((now (float-time))
                                                          (running (float-time (get-internal-run-time)))
                                                          (collections (- gc-elapsed collected)))
                                                      (setq worst (max worst (- (min (- now last) (- running ran))
                                                                                collections))
                                                            longest (max longest (- now last collections))
                                                            last now
                                                            ran running
                                                            collected gc-elapsed)))))
        (unwind-protect
            (progn
              ;; What earlier tests allocated is collected now, not as
              ;; this measures: a heap of all of them takes 130 ms.
              (garbage-collect)
              (setq start (float-time) last start ran (float-time (get-internal-run-time))
                    collected gc-elapsed collecting gc-elapsed)
              ;; 8 MB written as a program would, its scrollback 512 kB.
              (drover-remote-test-command "emit" :id "s1" :bytes (* 8 1024 1024) :keep (* 512 1024))
              (drover-remote-test-wait (lambda () (with-current-buffer mirror
                                                    (save-excursion (goto-char (point-max))
                                                                    (search-backward "EMITTED" nil t))))
                                       120))
          (cancel-timer ticker))
        (let* ((elapsed (- (float-time) start))
               (collections (- gc-elapsed collecting))
               (state (drover-remote-test-terminal "s1")))
          (drover-remote-test-wait (lambda () (equal (drover-remote-test-digest mirror)
                                                     (plist-get (drover-remote-test-terminal "s1") :digest)))
                                   20)
          (should (equal (drover-remote-test-digest mirror)
                         (plist-get (drover-remote-test-terminal "s1") :digest)))
          (ignore state)
          ;; The mirror holds the scrollback, not all that was written.
          (should (<= (buffer-size mirror) (+ (* 512 1024) 100)))
          (message "Fast output: 8 MB in %.2f s, the longest Emacs kept from its timers %.1f ms (%.1f ms passed), %.1f ms collecting"
                   elapsed (* 1000 worst) (* 1000 longest) (* 1000 collections))
          (should (< worst 0.1)))
        (kill-buffer mirror)))))

;;;; Backing off

(defun drover-remote-test--newest (peer kind)
  "Return the text of the newest event of KIND in PEER's history, or nil."
  (nth 2 (seq-find (lambda (event) (eq (nth 1 event) kind)) (drover-remote--peer-history peer))))

(defun drover-remote-test--dead-registration (dir)
  "Return a registration file in DIR of a server gone, and how long reaching it takes to fail.
Nothing listens on its port.  The value is (FILE . SECONDS): a
connection there is refused at once on GNU/Linux and macOS, after 2 s
on Windows, whose TCP sends its request twice more once refused."
  (let* ((listener (make-network-process :name "drover-dead" :server t :host "127.0.0.1" :service t
                                         :noquery t))
         (port (process-contact listener :service))
         (file (expand-file-name "gone.json" dir)))
    (delete-process listener)
    (with-temp-file file
      (insert (json-serialize (list :proto spyglass-wire-protocol :port port :token (make-string 64 ?a)))))
    (let* ((start (float-time))
           (probe (make-network-process :name "drover-refused" :host "127.0.0.1" :service port
                                        :nowait t :noquery t :sentinel #'ignore)))
      (drover-remote-test-wait (lambda () (not (eq (process-status probe) 'connect))) 10)
      (delete-process probe)
      (cons file (- (float-time) start)))))

(ert-deftest drover-remote-test-backoff ()
  "A peer unreachable is tried less and less often, its failures counted once in its history, tried at once when the user or the network says so.
The waits for attempts to fail count what a refused connection takes
on this system: 2 s on Windows."
  (drover-remote-test-with nil
    (let* ((drover-remote-backoff '(0.05 0.1 2.0))
           (dead (drover-remote-test--dead-registration dir))
           (refused (cdr dead)))
      (setq drover-remote-peers `(("agent" :dial t :local ,(car dead))))
      (drover-remote-mode 1)
      (let* ((peer (drover-remote--peer "agent"))
             (connection (drover-remote--peer-dialed peer)))
        (drover-remote-test-wait (lambda () (>= (spyglass-connection-attempts connection) 3))
                                 (+ 10 (* 3 refused)))
        (should (>= (spyglass-connection-attempts connection) 3))
        (drover-remote-test-wait (lambda () (spyglass-connection-next-attempt connection)) (+ 2 refused))
        ;; Backing off: the next attempt in about 2 s, which the state tells.
        (should (> (spyglass-connection-next-attempt connection) 0.5))
        (should (string-match-p "attempt [0-9]+, next in [0-9]s" (drover-remote--state-line peer)))
        ;; Each failure alike counted on one line.
        (let ((errors (seq-filter (lambda (event) (eq (nth 1 event) 'error)) (drover-remote--peer-history peer))))
          (should (= (length errors) 1))
          (should (>= (nth 3 (car errors)) 3)))
        (with-current-buffer (save-window-excursion (drover-remote-status) (get-buffer "*drover remote*"))
          (should (string-match-p "times since" (buffer-string)))
          (kill-buffer))
        ;; The user checking: tried now, its delays starting over.
        (drover-remote-check)
        (should (string-match-p "checked by the user" (drover-remote-test--newest peer 'retry)))
        (should (<= (spyglass-connection-attempts connection) 1))
        (drover-remote-test-wait (lambda () (and (spyglass-connection-next-attempt connection)
                                                 (> (spyglass-connection-next-attempt connection) 0.5)))
                                 (+ 5 (* 3 refused)))
        ;; Waking from sleep: tried now.
        (setf (car (drover-remote--state-network drover-remote--state)) (- (float-time) 3600))
        (drover-remote--look-out)
        (should (string-match-p "woke" (drover-remote-test--newest peer 'retry)))
        (drover-remote-test-wait (lambda () (and (spyglass-connection-next-attempt connection)
                                                 (> (spyglass-connection-next-attempt connection) 0.5)))
                                 (+ 5 (* 3 refused)))
        ;; The network changing: tried now.
        (setf (cdr (drover-remote--state-network drover-remote--state)) '("elsewhere"))
        (drover-remote--look-out)
        (should (string-match-p "network changed" (drover-remote-test--newest peer 'retry)))
        ;; Nothing changing: left to its delays.
        (drover-remote-test-wait (lambda () (and (spyglass-connection-next-attempt connection)
                                                 (> (spyglass-connection-next-attempt connection) 0.5)))
                                 (+ 5 (* 3 refused)))
        (let ((retries (seq-count (lambda (event) (eq (nth 1 event) 'retry)) (drover-remote--peer-history peer))))
          (drover-remote--look-out)
          (should (= (seq-count (lambda (event) (eq (nth 1 event) 'retry)) (drover-remote--peer-history peer))
                     retries)))))))

;;;; OpenCode sessions in full buffers

(defvar opencode-service-registration-file)
(defvar opencode-command)
(defvar opencode-notification-os-filter)

(defun drover-remote-test-oc-session (id)
  "Return this host's record of the agent's OpenCode session ID, or nil."
  (drover-changed-now)
  (drover-index-session (cons 'remote:agent (cons 'opencode id))))

(defun drover-remote-test-oc-requests (&optional method)
  "Return what reached the agent's OpenCode service, of METHOD if given, as (METHOD PATH BODY)."
  (mapcar (lambda (request) (append request nil))
          (plist-get (apply #'drover-remote-test-command "oc-requests" (and method (list :method method)))
                     :requests)))

(defun drover-remote-test-start-oc (dir access &rest environment)
  "Start the agent in DIR with its OpenCode service, granting ACCESS, ENVIRONMENT more; connect.
Its sessions ses_a and ses_b are listed here once it is connected."
  (let ((process-environment (append (list "DROVER_AGENT_OPENCODE=1" (concat "DROVER_AGENT_ACCESS=" access))
                                     environment process-environment)))
    (drover-remote-test-connect (drover-remote-test-start-agent dir)))
  (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) (intern access))))
  (drover-remote-test-command "oc-add" :sessions [["ses_a" "Agent work"] ["ses_b" "Other work"]])
  (drover-remote-test-wait (lambda () (and (drover-remote-test-oc-session "ses_a") (drover-remote-test-oc-session "ses_b"))))
  (should (drover-remote-test-oc-session "ses_a")))

(defun drover-remote-test-open-oc (id)
  "Open the agent's OpenCode session ID as RET does; return its buffer once shown."
  (drover-open (drover-remote-test-oc-session id))
  (let ((buffer (drover-remote-test-wait
                 (lambda ()
                   (let ((buffer (window-buffer (selected-window))))
                     (and (eq (buffer-local-value 'major-mode buffer) 'opencode-session-mode)
                          (equal (buffer-local-value 'opencode-session-id buffer) id)
                          (buffer-local-value 'drover-remote--shown buffer)
                          buffer))))))
    (should buffer)
    buffer))

(defmacro drover-remote-test-oc-isolated (&rest body)
  "Run BODY with opencode.el loaded, its local service out of reach.
Its registration and CLI name nothing, and drover's OpenCode backend,
which loading opencode.el registers, is dropped, lest it follow the
user's service: only the services BODY registers are reached."
  (declare (indent 0) (debug t))
  `(progn
     (require 'opencode nil t)
     (let ((opencode-service-registration-file
            (expand-file-name (make-temp-name "drover-no-opencode-") temporary-file-directory))
           (opencode-command "drover-test-no-opencode")
           (opencode-notification-os-filter nil))
       (when (assq 'opencode drover--backends)
         (drover-unregister-backend 'opencode))
       ,@body)))

(defmacro drover-remote-test-with-oc (&rest body)
  "Run BODY with this host's opencode.el following no service but those BODY opens."
  (declare (indent 0) (debug t))
  `(progn
     (require 'opencode nil t)
     (skip-unless (fboundp 'opencode-service-register))
     (unwind-protect (drover-remote-test-oc-isolated ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-live-p buffer) (buffer-local-value 'opencode--buffer-service buffer))
           (kill-buffer buffer)))
       (when-let* ((service (opencode-service-get "agent")))
         (opencode-service-unregister service)
         (opencode--service-reset service)
         (remhash "agent" opencode--services))
       (opencode-transport-unregister-relay "agent")
       (clrhash drover-remote--oc-buffers))))

(ert-deftest drover-remote-test-oc-pieces ()
  "An event stream goes to a peer in pieces of whole characters, lines when short."
  (let ((drover-remote--oc-piece 8))
    (should (= (drover-remote--oc-cut (encode-coding-string "ab\ncd" 'utf-8)) 3))
    (should (= (drover-remote--oc-cut (encode-coding-string "abc" 'utf-8)) 0))
    ;; é is two bytes, the second a continuation: never cut between them.
    (let ((bytes (encode-coding-string "abcdefgéxyz" 'utf-8)))
      (should (= (drover-remote--oc-cut bytes) 7))
      (should (equal (decode-coding-string (substring bytes 0 7) 'utf-8) "abcdefg")))
    (let ((sent nil)
          (pending (list (encode-coding-string "éééééé\nrest" 'utf-8))))
      (cl-letf (((symbol-function 'drover-remote--send)
                 (lambda (_connection message) (push (plist-get message :d) sent))))
        (drover-remote--oc-flush nil "id" pending))
      ;; Nothing lost nor cut within a character; a short tail without
      ;; its line's end waits for it.
      (should (equal (concat (apply #'concat (reverse sent)) (decode-coding-string (car pending) 'utf-8))
                     "éééééé\nrest"))
      (should (< (length (car pending)) 8))
      (should (seq-every-p (lambda (piece) (<= (string-bytes piece) 8)) sent)))))

(ert-deftest drover-remote-test-oc-refusals ()
  "A peer's OpenCode requests are checked against its access, whatever it greyed out."
  (should-not (drover-remote--oc-refusal 'read 'get "/api/session/ses_a/message?limit=5"))
  (should (drover-remote--oc-refusal 'read 'post "/api/session/ses_a/prompt"))
  (should-not (drover-remote--oc-refusal 'act 'post "/api/session/ses_a/prompt"))
  (should-not (drover-remote--oc-refusal 'act 'delete "/api/session/ses_a/inbox/msg_1"))
  (should-not (drover-remote--oc-refusal 'act 'delete "/api/session/ses_a/revert"))
  (should (drover-remote--oc-refusal 'act 'delete "/api/session/ses_a"))
  (should (drover-remote--oc-refusal 'act 'delete "/api/project/prj_1"))
  (should-not (drover-remote--oc-refusal 'full 'delete "/api/session/ses_a"))
  (should (drover-remote--oc-refusal 'full 'get "/etc/passwd"))
  (should (drover-remote--oc-refusal 'full 'get "/api/session x"))
  (should (drover-remote--oc-refusal 'full nil "/api/session"))
  (should (drover-remote--oc-refusal nil 'post "/api/session")))

(ert-deftest drover-remote-test-oc-answers-are-text ()
  "The relay's own answers carry their bodies as text: a reason not ASCII, cut, is sent all the same."
  (let ((peer (drover-remote--peer-make :name "core" :properties '(:access read)))
        (why (concat "no service at C:/Users/élodie/: " (make-string 400 ?x)))
        (answers nil))
    (cl-letf (((symbol-function 'drover-remote--serves-opencode-p) #'always)
              ((symbol-function 'opencode-call-with-service)
               (lambda (_service _ensure _then else) (funcall else why))))
      (drover-remote--on-oc peer (list :m "post" :p "/api/session/ses_a/prompt")
                            (lambda (answer &rest _) (push answer answers)))
      (setf (drover-remote--peer-properties peer) '(:access full))
      (drover-remote--on-oc peer (list :m "get" :p "/api/session")
                            (lambda (answer &rest _) (push answer answers))))
    (pcase-let ((`(,unavailable ,refused) answers))
      (should (= (plist-get refused :st) 403))
      (should (= (plist-get unavailable :st) 503))
      (should (string-search "élodie" (plist-get unavailable :b)))
      (should (string-search "…" (plist-get unavailable :b)))
      (dolist (answer answers)
        (should (json-serialize answer))))))

(ert-deftest drover-remote-test-oc-stream-paths ()
  "A peer streams the event stream with whatever query, and nothing else of the service."
  (let ((peer (drover-remote--peer-make :name "viewer" :properties '(:access full)))
        (drover-remote--oc-relayed (make-hash-table :test #'eq))
        (connection (list 'connection))
        (asked nil))
    (cl-letf (((symbol-function 'drover-remote--serves-opencode-p) #'always)
              ((symbol-function 'drover-remote--oc-service-then)
               (lambda (_reply function) (funcall function (list :url "http://127.0.0.1:1"))))
              ((symbol-function 'opencode-service-authorization) (lambda (_) "Basic x"))
              ((symbol-function 'opencode-transport-request)
               (lambda (_method url &rest _) (push url asked) (list 'exchange))))
      (cl-flet ((status (path)
                  (let (answer)
                    (drover-remote--on-oc-stream peer connection (list :id "viewer-1" :p path)
                                                 (lambda (reply &rest _) (setq answer reply)))
                    (plist-get answer :st))))
        (dolist (path '("/api/event" "/api/event?experimental.progress=changes" "/api/event?types=a&types=b%2Ec"))
          (should (= (status path) 200))
          (should (equal (pop asked) (concat "http://127.0.0.1:1" path))))
        (dolist (path '(nil "/api/session" "/api/events" "/api/event/x" "/api/event?a b" "/api/event?é=1" "/api/event\n" "/api/event?a=b\r\nX: y"
                            "x/api/event"))
          (should (= (status path) 403))
          (should-not asked))))))

(ert-deftest drover-remote-test-oc-buffer ()
  "RET on another host's OpenCode session opens it in a full buffer, talking to its service through its host."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (save-window-excursion
        (let* ((buffer (drover-remote-test-open-oc "ses_a"))
               (service (opencode-service-get "agent")))
          (should (equal (buffer-name buffer) "*OpenCode@agent: Agent work*"))
          (drover-remote-test-shows buffer "First reply of Agent work")
          ;; Its session is the host's: drover's keys act on it through the host.
          (with-current-buffer buffer
            (should (equal (drover-session-id (drover-session-at-point)) '(opencode . "ses_a")))
            (should (equal (drover-session-host (drover-session-at-point)) "agent"))
            (should (equal (opencode-location) "C:/Users/agent/project/")))
          (should (eq (drover-session-buffer (drover-remote-test-oc-session "ses_a")) buffer))
          ;; This host holds no password of that service: its host adds its own.
          (should-not (plist-get (opencode-call-with-service service (lambda () (opencode-sv opencode-service-connection)))
                                 :password))
          (should (string-prefix-p "relay://" (plist-get (opencode-call-with-service
                                                           service (lambda () (opencode-sv opencode-service-connection)))
                                                          :url)))
          ;; Its events stream through the host: one stream there.
          (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)))
          (should (= (plist-get (drover-remote-test-command "oc-streams") :streams) 1))
          ;; A prompt sent here reaches the service there; its reply streams back.
          (with-current-buffer buffer
            (opencode-session-send "hello there" :show t))
          (drover-remote-test-shows buffer "Echo: hello there")
          (should (seq-find (lambda (request) (equal (nth 1 request) "/api/session/ses_a/prompt"))
                            (drover-remote-test-oc-requests "POST")))
          ;; The history of the link names the session prompted and the request, the same on both hosts.
          (let ((asked (seq-find (lambda (text) (string-prefix-p "asked its OpenCode to send" text))
                                 (mapcar (lambda (event) (nth 2 event))
                                         (drover-remote--peer-history (drover-remote--peer "agent"))))))
            (should (string-match "\\`asked its OpenCode to send opencode/ses_a \"Agent work\", request \\([A-Za-z0-9._-]+\\)\\'"
                                  asked))
            (should (member (format "asked OpenCode to send opencode/ses_a \"Agent work\", request %s" (match-string 1 asked))
                            (mapcar (lambda (event) (aref event 1))
                                    (plist-get (drover-remote-test-command "history" :peer "viewer") :events)))))
          ;; A turn another client runs there shows here too.
          (drover-remote-test-command "oc-turn" :id "ses_a" :text "from elsewhere")
          (drover-remote-test-shows buffer "Echo: from elsewhere")
          ;; RET again shows the same buffer.
          (should (eq (drover-remote-test-open-oc "ses_a") buffer))
          ;; Archived there: closed here, as archiving closes it here,
          ;; what was typed at its prompt kept in the kill ring.
          (let ((other (drover-remote-test-open-oc "ses_b"))
                (kill-ring nil))
            (drover-remote-test-shows other "First reply of Other work")
            (with-current-buffer other
              (goto-char (point-max))
              (insert "typed, not sent"))
            (drover-remote-test-command "oc-archive" :id "ses_b")
            (drover-remote-test-wait (lambda () (not (buffer-live-p other))))
            (should-not (buffer-live-p other))
            (should (equal (car kill-ring) "typed, not sent")))
          ;; The local service is untouched: no buffer, no stream.
          (should-not (gethash "ses_a" opencode-session-buffers))
          ;; Killed here, the session runs on there.
          (kill-buffer buffer)
          (should-not (drover-remote--oc-buffer "agent" '(opencode . "ses_a")))
          (drover-remote-test-wait (lambda () (= (plist-get (drover-remote-test-command "oc-streams") :streams) 0)) 10)
          (should (= (plist-get (drover-remote-test-command "oc-streams") :streams) 0)))))))

(ert-deftest drover-remote-test-oc-question-in-panel ()
  "A question of another host's OpenCode session is answered here as one of this host's, through its host's relay."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (drover-remote-test-command "oc-ask" :id "ses_a" :form "frm_1")
      (save-window-excursion
        (delete-other-windows)
        (let ((list (selected-window)))
          (unwind-protect
              (progn
                (drover-respond (drover-remote-test-oc-session "ses_a"))
                (drover-remote-test-wait (lambda () (get-buffer "*OpenCode question*")))
                (should (eq (window-buffer (selected-window)) (get-buffer "*OpenCode question*")))
                ;; As opencode.el asks a question of this host's: in place, the session named first,
                ;; the options with their descriptions.
                (let ((text (drover-remote-test-panel-text)))
                  (should (string-prefix-p "Agent work  " text))
                  (should (string-search "The fix can go left, which is cheap." text))
                  (should (string-search "❓ Which way should the fix go?" text))
                  (should (string-search "1. Left\n     Cheap and quick\n  2. Right\n     Safer\n" text)))
                ;; Its buffer here is the session's, opened in no window.
                (let ((buffer (drover-remote--oc-buffer "agent" '(opencode . "ses_a"))))
                  (should buffer)
                  (should-not (get-buffer-window buffer t)))
                (execute-kbd-macro (kbd "1 2 C-c C-c"))
                (should-not (get-buffer "*OpenCode question*"))
                (should (eq (selected-window) list)))
            (opencode-question-close))))
      ;; The answer reached the service there, through its host.
      (drover-remote-test-wait (lambda () (seq-find (lambda (request)
                                                      (equal (nth 1 request) "/api/session/ses_a/form/frm_1/reply"))
                                                    (drover-remote-test-oc-requests "POST"))))
      (let ((reply (seq-find (lambda (request) (equal (nth 1 request) "/api/session/ses_a/form/frm_1/reply"))
                             (drover-remote-test-oc-requests "POST"))))
        (should reply)
        (should (equal (json-parse-string (nth 2 reply) :object-type 'alist)
                       '((answer (q0 . "Left") (q1 . ["Lint"])))))))))

(ert-deftest drover-remote-test-oc-move ()
  "The directory action moves another host's OpenCode session to a directory of that host.
The directories are its host's, which its service lists through the relay."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (save-window-excursion
        (let ((buffer (drover-remote-test-open-oc "ses_a"))
              (offered nil))
          (drover-remote-test-shows buffer "First reply of Agent work")
          (with-current-buffer buffer
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt table _predicate _require initial &rest _)
                         (setq offered (list initial (sort (all-completions "C:/Users/agent/" table) #'string<)))
                         "../other")))
              (call-interactively #'drover-prompt-directory)))
          (should (equal offered '("C:/Users/agent/project/" ("other/" "project/"))))
          (should (drover-remote-test-wait (lambda ()
                                             (seq-find (lambda (request) (equal (nth 1 request) "/api/session/ses_a/move"))
                                               (drover-remote-test-oc-requests "POST")))))
          ;; The buffer follows its session once the service tells the move, and says so.
          (should (drover-remote-test-wait (lambda () (equal (buffer-local-value 'opencode-session-location buffer)
                                                     "C:/Users/agent/other/"))))
          (drover-remote-test-shows buffer "Moved to C:/Users/agent/other/")
          ;; Its host's record follows too.
          (should (drover-remote-test-wait (lambda () (equal (drover-session-directory (drover-remote-test-oc-session "ses_a"))
                                                     "C:/Users/agent/other"))))
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-oc-read-only ()
  "A host granting read access lets this one read its OpenCode sessions, not change them."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "read")
      (save-window-excursion
        (let ((buffer (drover-remote-test-open-oc "ses_a"))
              (failure nil))
          (drover-remote-test-shows buffer "First reply of Agent work")
          (with-current-buffer buffer
            (opencode-session-send "not allowed" :else (lambda (error) (setq failure error))))
          (drover-remote-test-wait (lambda () failure))
          (should (eql (opencode-error-status failure) 403))
          (should (string-match-p "read access" (opencode-error-message failure)))
          ;; Nothing reached the service but what reads.
          (should-not (drover-remote-test-oc-requests "POST"))
          (should-not (drover-remote-test-oc-requests "DELETE"))
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-oc-survives-a-drop ()
  "The link dropping, an OpenCode buffer follows its session again as it comes back, what ran meanwhile shown."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (let ((drover-remote-backoff '(1.0 1.0)))
        (drover-remote-test-start-oc dir "act")
        (save-window-excursion
          (let ((buffer (drover-remote-test-open-oc "ses_a"))
                (service (opencode-service-get "agent"))
                (peer (drover-remote--peer "agent")))
            (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)))
            (drover-remote-test-command "oc-turn" :id "ses_a" :text "during the outage" :delay 0.4)
            (spyglass-connection-drop-stream (drover-remote--peer-dialed peer))
            (drover-remote-test-wait (lambda () (not (opencode-call-with-service service #'opencode-events-connected-p))) 5)
            (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)) 20)
            (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)) 20)
            (drover-remote-test-shows buffer "Echo: during the outage")
            ;; Still talking to it.
            (with-current-buffer buffer
              (opencode-session-send "after" :show t))
            (drover-remote-test-shows buffer "Echo: after")
            (kill-buffer buffer)))))))

(ert-deftest drover-remote-test-oc-survives-a-restart ()
  "The remote layer restarting, as reloading drover does, an OpenCode buffer follows its session again once its host is back."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (save-window-excursion
        (let ((buffer (drover-remote-test-open-oc "ses_a"))
              (service (opencode-service-get "agent")))
          (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)))
          (drover-remote-mode -1)
          (should (opencode-svc-closed service))
          (should (string-match-p "closed" (format "%s" (buffer-local-value 'header-line-format buffer))))
          (drover-remote-mode 1)
          (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
          (drover-remote-test-wait (lambda () (not (opencode-svc-closed service))))
          (should-not (opencode-svc-closed service))
          (should (eq (opencode-service-get "agent") service))
          (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)) 10)
          (drover-remote-test-wait (lambda () (not (local-variable-p 'header-line-format buffer))))
          (should-not (local-variable-p 'header-line-format buffer))
          ;; Its buffer talks to its session again.
          (with-current-buffer buffer
            (opencode-session-send "after the restart" :show t))
          (drover-remote-test-shows buffer "Echo: after the restart")
          ;; Archived there, it closes here as before the restart.
          (drover-remote-test-command "oc-archive" :id "ses_a")
          (drover-remote-test-wait (lambda () (not (buffer-live-p buffer))))
          (should-not (buffer-live-p buffer)))))))

(ert-deftest drover-remote-test-oc-reopened-from-the-list ()
  "RET on a session whose buffer outlived its host's OpenCode service follows that service again."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (save-window-excursion
        (let ((buffer (drover-remote-test-open-oc "ses_a"))
              (service (opencode-service-get "agent"))
              (failure nil))
          (drover-remote-test-wait (lambda () (opencode-call-with-service service #'opencode-events-connected-p)))
          ;; Closed while its host stays connected, as a remote layer
          ;; of an older drover left it.
          (opencode-service-unregister service)
          (with-current-buffer buffer
            (opencode-session-send "refused" :else (lambda (error) (setq failure error))))
          (drover-remote-test-wait (lambda () failure))
          (should (string-match-p "closed" (opencode-error-describe failure)))
          (should (eq (drover-remote-test-open-oc "ses_a") buffer))
          (should-not (opencode-svc-closed service))
          (with-current-buffer buffer
            (opencode-session-send "reopened" :show t))
          (drover-remote-test-shows buffer "Echo: reopened")
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-mirror-not-offered ()
  "A host not set up to share its terminals shows its sessions as it tells them, saying why."
  (drover-remote-test-with nil
    (with-environment-variables (("DROVER_AGENT_ACCESS" "full")
                                 ("DROVER_AGENT_CAPS" (string-join (remove "mirror" drover-remote-capabilities) ",")))
      (drover-remote-test-connect (drover-remote-test-start-agent dir)))
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-command "terminal" :id "s1")
    (drover-remote-test-synced 2)
    (drover-remote-test-wait (lambda () (drover-remote--peer-granted (drover-remote--peer "agent"))))
    (save-window-excursion
      (let ((view (drover-remote-test-open "s1")))
        (should (eq (buffer-local-value 'major-mode view) 'drover-remote-session-mode))
        (should (equal (buffer-local-value 'drover-remote--note view) "agent shares no terminal"))
        (with-current-buffer view
          (should (search-forward "Terminal" nil t)))
        (should-not (drover-remote-test-shares))
        ;; Its actions still work.
        (should (drover-supports-p (drover-remote-test-session "s1") :rename))
        (kill-buffer view)))))

(ert-deftest drover-remote-test-oc-not-offered ()
  "A host not relaying an OpenCode service shows its OpenCode sessions as it tells them, saying why."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "full" (concat "DROVER_AGENT_CAPS="
                                                      (string-join (remove "opencode" drover-remote-capabilities) ",")))
      (save-window-excursion
        (drover-open (drover-remote-test-oc-session "ses_a"))
        (let ((view (window-buffer (selected-window))))
          (should (eq (buffer-local-value 'major-mode view) 'drover-remote-session-mode))
          (should (string-match-p "agent relays no OpenCode service" (buffer-local-value 'drover-remote--note view)))
          (should-not (opencode-service-get "agent"))
          (should-not (drover-remote-test-oc-requests))
          (kill-buffer view))))))

;;;; Searching what was said there

(defconst drover-remote-test--capybara "11111111-1111-4111-8111-111111111111"
  "The conversation of the agent's Claude Code speaking of a capybara.")

(defconst drover-remote-test--build "22222222-2222-4222-8222-222222222222"
  "The conversation of the agent's Claude Code speaking of something else.")

(defun drover-remote-test-start-searching (dir &rest environment)
  "Start the agent in DIR with Claude Code's transcripts and an OpenCode service.
ENVIRONMENT is more of it.  Two conversations of Claude Code, one
speaking of a capybara, and two OpenCode sessions, ses_a speaking of it
too, are listed here once it is connected."
  (let ((claude (expand-file-name "agent-claude" dir)))
    (let ((drover-claude-code-home claude))
      (drover-fixture-claude drover-remote-test--capybara (expand-file-name "work/alpha/" dir)
                             :prompt "Teach the capybara to swim" :reply "The capybara swims now")
      (drover-fixture-claude drover-remote-test--build (expand-file-name "work/beta/" dir)
                             :prompt "Fix the build" :reply "It builds"))
    (apply #'drover-remote-test-start-oc dir "read" (concat "DROVER_AGENT_CLAUDE=" claude) environment))
  (drover-remote-test-command "oc-turn" :id "ses_a" :text "the capybara dives")
  (drover-remote-test-wait
   (lambda () (= 2 (seq-count (lambda (session) (eq (drover-session-origin session) 'claude-code))
                              (drover-remote-test-remote)))))
  (should (= 2 (seq-count (lambda (session) (eq (drover-session-origin session) 'claude-code))
                          (drover-remote-test-remote)))))

(defun drover-remote-test-search (query)
  "Search what was said for QUERY as `drover-search-text' does; return its result."
  (let ((result nil))
    (drover-search-text query (lambda (value) (setq result value)))
    (drover-remote-test-wait (lambda () result) 30)
    (should result)
    result))

(defun drover-remote-test-found (result)
  "Return the sessions RESULT of `drover-search-text' found, as (HOST ID SNIPPET)."
  (sort (mapcar (pcase-lambda (`(,session ,snippet ,_count))
                  (list (drover-session-host session) (or (drover-session-engine-id session)
                                                          (cdr-safe (drover-session-id session)))
                        snippet))
                (plist-get result :sessions))
        :key #'cadr))

(ert-deftest drover-remote-test-search-matches ()
  "A match travels named by its session, its snippet and position bounded; anything else is dropped."
  (let ((huge (make-string 500000 ?x)))
    (should (equal (drover-remote--decode-match '(:k ["opencode" "ses_a"] :s "the capybara" :p "msg_1")
                                                "core" 'remote:core)
                   '(:key (remote:core opencode . "ses_a") :snippet "the capybara" :position "msg_1")))
    (should (equal (drover-remote--decode-match '(:e "claude-code" :i "u-1" :s "x" :p 12) "core" 'remote:core)
                   '(:engine claude-code :id "u-1" :host "core" :snippet "x" :position 12)))
    (let ((match (drover-remote--decode-match (list :k ["opencode" "ses_a"] :s huge :p huge) "core" 'remote:core)))
      ;; Cut, an ellipsis after.
      (should (<= (length (plist-get match :snippet)) (1+ drover-remote-search-snippet)))
      (should (<= (length (plist-get match :position)) 129)))
    (should-not (drover-remote--decode-match '(:k ["Bad Name" "x"] :s "x") "core" 'remote:core))
    (should-not (drover-remote--decode-match '(:e "claude-code" :i [1 2]) "core" 'remote:core))
    (should-not (drover-remote--decode-match ["not" "an" "object"] "core" 'remote:core))
    (should-not (plist-get (drover-remote--decode-match '(:k ["a" "b"] :p (1 2)) "core" 'remote:core)
                           :position))
    ;; As this host sends them: plain, bounded, by key or by engine.
    (should (equal (drover-remote--wire-match (list :key '(opencode . "ses_a")
                                                    :snippet (propertize "hit" 'face 'bold) :position "msg_1"))
                   '(:k ["opencode" "ses_a"] :s "hit" :p "msg_1")))
    (should (equal (drover-remote--wire-match '(:engine claude-code :id "u-1" :snippet "hit" :position 4))
                   '(:e "claude-code" :i "u-1" :s "hit" :p 4)))
    (should (<= (length (plist-get (drover-remote--wire-match (list :key '(a . "b") :snippet huge)) :s))
                (1+ drover-remote-search-snippet)))
    (should-not (drover-remote--wire-match '(:snippet "no session")))))

(ert-deftest drover-remote-test-search-there ()
  "Searching what was said here searches another host's sessions there, with its own backends, every one."
  (skip-unless (executable-find "rg"))
  (drover-remote-test-with nil
    (drover-remote-test-start-searching dir)
    (let ((result (drover-remote-test-search "capybara")))
      ;; Found there by its transcripts and its OpenCode service, named
      ;; here as the agent's sessions, with snippets of what was said.
      (should (equal (mapcar #'butlast (drover-remote-test-found result))
                     `(("agent" ,drover-remote-test--capybara) ("agent" "ses_a"))))
      (should (seq-every-p (lambda (found) (string-match-p "capybara" (nth 2 found)))
                           (drover-remote-test-found result)))
      (should-not (plist-get result :failed))
      (should (equal (plist-get (drover-remote-test-stats) :searches) 1))
      (should (member '("search" "capybara" :false) (drover-remote-test-calls "search"))))
    ;; As many matches as the search takes, there too.
    (let ((drover-search-text-limit 1))
      (should (= 1 (length (plist-get (drover-remote-test-search "capybara") :sessions)))))
    ;; Every session is searched there, whatever the list's filter here.
    (let ((drover-filter '(:host (local))))
      (should (length= (plist-get (drover-remote-test-search "capybara") :sessions) 2))
      (should (length= (drover-remote-test-calls "search") 3)))
    ;; An archived session there is searched too, once fetched, whether
    ;; archived ones show here or not.
    (drover-remote-test-command "oc-archive" :id "ses_a")
    (drover-remote-test-wait (lambda () (let ((session (drover-remote-test-oc-session "ses_a")))
                                          (or (null session) (drover-session-archived-p session)))))
    (let ((drover-search-fetch-age 0))
      (drover-search--fetch))
    (should (drover-remote-test-wait (lambda () (seq-find (lambda (session)
                                                            (and (equal (drover-session-id session)
                                                                        '(opencode . "ses_a"))
                                                                 (drover-session-archived session)))
                                                          (drover-known-sessions nil t)))))
    (should-not drover-show-archived)
    (should (member "ses_a" (mapcar #'cadr (drover-remote-test-found (drover-remote-test-search "capybara")))))))

(ert-deftest drover-remote-test-search-stops-there ()
  "A search typed past, or whose link drops, stops there; one failing there says so."
  (drover-remote-test-with nil
    (drover-remote-test-start-searching dir)
    (drover-remote-test-command "search-set" :delay 5)
    ;; Typed past: stopped there.
    (let ((stop (drover-search-text "capybara" #'ignore)))
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "search")))
      (funcall stop)
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "search-cancel")))
      (should (equal (mapcar #'cadr (drover-remote-test-calls "search-cancel")) '("capybara")))
      (should (equal (plist-get (plist-get (drover-remote-test-command "stats" :peer "viewer") :peer)
                                :searches-stopped)
                     1)))
    (should (= 0 (hash-table-count drover-remote--searches)))
    ;; The link dropping ends it here, and stops it there.
    (let ((result nil))
      (drover-search-text "capybara" (lambda (value) (setq result value)))
      (drover-remote-test-wait (lambda () (= 2 (length (drover-remote-test-calls "search")))))
      (spyglass-connection-drop-stream (drover-remote--peer-connection (drover-remote--peer "agent")))
      (drover-remote-test-wait (lambda () result))
      (should (string-match-p "link to agent ended" (cdr (assq 'remote:agent (plist-get result :failed)))))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state (drover-remote--peer "agent")) 'open)))
      (drover-remote-test-wait (lambda () (= 2 (length (drover-remote-test-calls "search-cancel")))))
      (should (= 2 (length (drover-remote-test-calls "search-cancel")))))
    ;; Failing there: what it found stays, the failure told.
    (drover-remote-test-command "search-set" :delay 0.01 :failure "its index is broken")
    (let ((result (drover-remote-test-search "capybara")))
      (should (equal (cdr (assq 'remote:agent (plist-get result :failed)))
                     "OpenCode: its index is broken")))))

;;;; Cloning a conversation to another host

(ert-deftest drover-remote-test-clone-rewrite ()
  "The records' spelling of a directory is rewritten as pieces arrive, one cut between two pieces found whole."
  (let* ((pairs (list (cons "\"cwd\":\"/a/b\"" "\"cwd\":\"C:\\\\x\"")))
         (text "{\"cwd\":\"/a/b\",\"x\":1}\n{\"cwd\":\"/a/bc\"}\n{\"cwd\":\"/a/b\"}\n")
         (expected (string-replace "\"cwd\":\"/a/b\"" "\"cwd\":\"C:\\\\x\"" text)))
    (dotimes (cut (1+ (length text)))
      (let* ((first (drover-remote--clone-rewrite "" (substring text 0 cut) pairs nil))
             (second (drover-remote--clone-rewrite (cdr first) (substring text cut) pairs t)))
        (should (equal (concat (car first) (car second)) expected))))
    ;; A byte a piece.
    (let ((carry "") (out nil))
      (dotimes (i (length text))
        (let ((cut (drover-remote--clone-rewrite carry (substring text i (1+ i)) pairs (= i (1- (length text))))))
          (push (car cut) out)
          (setq carry (cdr cut))))
      (should (equal (apply #'concat (nreverse out)) expected)))))

(ert-deftest drover-remote-test-clone-directories ()
  "A clone goes under the directory a peer's table maps, else under this host's home, as it was under the peer's."
  (let* ((root (file-name-as-directory (make-temp-file "drover-clone-dirs" t)))
         (peer (drover-remote--peer-make
                :name "core"
                :properties (list :directories (list (cons "C:/Users/val/local/" (expand-file-name "mine/" root)))))))
    (unwind-protect
        (progn
          (should (equal (drover-remote--clone-map peer "C:/Users/val/local/source/x/" "local/source/x/")
                         (cons (expand-file-name "mine/source/x/" root) nil)))
          (make-directory (expand-file-name "mine/source/x/" root) t)
          ;; Drive letters and case as Windows has them, backslashes too.
          (should (equal (drover-remote--clone-map peer "c:\\users\\VAL\\local\\source\\x" nil)
                         (cons (expand-file-name "mine/source/x/" root) t)))
          ;; Not mapped: under this host's home, as it was under the peer's.
          (should (equal (car (drover-remote--clone-map peer "/home/val/work/y/" "work/y/"))
                         (file-name-as-directory (expand-file-name "work/y/" "~"))))
          (should-not (drover-remote--clone-map peer "/home/val/../../etc/" "../../etc/"))
          (should-not (drover-remote--clone-map peer "/srv/x/" "/srv/x/"))
          (should-not (drover-remote--clone-map peer "/srv/x/" nil))
          (should (equal (drover-remote--clone-home-relative (expand-file-name "~/local/x")) "local/x/"))
          (should-not (drover-remote--clone-home-relative "/nowhere/x/")))
      (delete-directory root t))))

(ert-deftest drover-remote-test-clone-description ()
  "What a peer describes of a clone is checked: names of files under the clone alone, sizes, engines, a bound."
  (let ((good (list :x "viewer-1-2" :engine "claude-code" :id drover-remote-test--capybara :title "T"
                    :directory "/a/" :home "a/" :cwd "/a" :origin "agent-session://viewer/claude-code/x"
                    :size 3 :parts [["x.jsonl" 3]])))
    (should (equal (plist-get (drover-remote--clone-description good) :parts) '(("x.jsonl" 3))))
    (should (eq (plist-get (drover-remote--clone-description good) :engine) 'claude-code))
    (dolist (name '("../x" "/etc/passwd" "a\\b" "C:x" "a//b" "~/x" "" "a/./b"))
      (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :parts (vector (vector name 1)))))))
    (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :parts [["x" -1]]))))
    (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :engine "rm"))))
    (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :id "a b/../c"))))
    (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :x "a b"))))
    (let ((drover-remote-clone-limit 10))
      (should (stringp (drover-remote--clone-description (plist-put (copy-sequence good) :parts [["a" 6] ["b" 6]])))))
    (should (<= (length (plist-get (drover-remote--clone-description
                                    (plist-put (copy-sequence good) :title (make-string 500000 ?t)))
                                   :title))
                (1+ drover-line-limit)))))

(ert-deftest drover-remote-test-clone-needs-the-remote-layer ()
  "Without the remote layer, nothing is cloned, and the command says what it needs."
  (let ((drover-clone-function nil)
        (session (drover-session-create :backend 'fake :id "x" :engine 'claude-code :engine-id "x")))
    (should-not (drover-clone-p session))
    (should-error (drover-clone session) :type 'user-error)))

(ert-deftest drover-remote-test-clone-records ()
  "A file of records is copied to its last whole record; its working directory is read as written."
  (let ((file (make-temp-file "drover-records")))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region "{\"cwd\":\"C:\\\\Users\\\\vål\",\"a\":1}\n{\"b\":2}\n{\"partial" nil file nil 'silent))
          (should (= (drover-lines-size file) (string-bytes "{\"cwd\":\"C:\\\\Users\\\\vål\",\"a\":1}\n{\"b\":2}\n")))
          (should (equal (drover-recorded-cwd file) "C:\\\\Users\\\\vål")))
      (delete-file file))))

(ert-deftest drover-remote-test-clone-opencode-body ()
  "An OpenCode export becomes an import as it is, its location added; one shaped otherwise is parsed."
  (let ((export "{\"data\":{\"info\":{\"id\":\"ses_a\",\"title\":\"vå\"},\"messages\":[{\"id\":\"m1\"}]}}\n"))
    (should (equal (drover-remote--oc-import-body (encode-coding-string export 'utf-8) "/w/x")
                   (encode-coding-string
                    "{\"info\":{\"id\":\"ses_a\",\"title\":\"vå\"},\"messages\":[{\"id\":\"m1\"}],\"location\":{\"directory\":\"/w/x\"}}"
                    'utf-8))))
  (let ((body (drover-remote--oc-import-body
               (encode-coding-string "{\"data\":{\"messages\":[],\"info\":{\"id\":\"ses_b\",\"x\":null}}}" 'utf-8)
               "/w/y")))
    (should (equal (json-parse-string (decode-coding-string body 'utf-8) :object-type 'plist :null-object :null)
                   '(:info (:id "ses_b" :x :null) :messages [] :location (:directory "/w/y")))))
  (if (memq system-type '(windows-nt ms-dos))
      (let ((default-directory "d:/work/"))
        ;; Rooted without a drive, it is on the drive of `default-directory'.
        (should (equal (drover-remote--oc-clone-directory "/w/x/") "D:/w/x"))
        (should (equal (drover-remote--oc-clone-directory "c:/Users/x/") "C:/Users/x")))
    (should (equal (drover-remote--oc-clone-directory "/w/x/") "/w/x"))))

(defmacro drover-remote-test-cloning (&rest body)
  "Run BODY as the host `viewer', its engines' homes throwaway under `home'."
  (declare (indent 0) (debug t))
  `(drover-remote-test-with nil
     (drover-test-with-homes
       ,@body)))

(defun drover-remote-test-clone-start (dir access &rest environment)
  "Start the agent in DIR granting ACCESS, with ENVIRONMENT more, and connect."
  (let ((process-environment (append (cons (concat "DROVER_AGENT_ACCESS=" access) environment)
                                     process-environment)))
    (drover-remote-test-connect (drover-remote-test-start-agent dir)))
  (drover-remote-test-wait (lambda () (eq (drover-remote--peer-granted (drover-remote--peer "agent")) (intern access))))
  (drover-remote-test-wait (lambda () (member "clone" (drover-remote--peer-caps (drover-remote--peer "agent"))))))

(defun drover-remote-test-engine-session (engine id)
  "Return this host's record of the agent's conversation ID of ENGINE, once listed."
  (drover-remote-test-wait
   (lambda ()
     (drover-changed-now)
     (seq-find (lambda (session) (and (eq (drover-session-engine session) engine)
                                      (equal (drover-session-engine-id session) id)))
               (drover-remote-test-remote)))))

(defun drover-remote-test-rewritten (file from to)
  "Return FILE's bytes, the records' working directory FROM written TO."
  (string-replace (encode-coding-string (concat "\"cwd\":" (json-serialize from)) 'utf-8)
                  (encode-coding-string (concat "\"cwd\":" (json-serialize to)) 'utf-8)
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file)
                    (buffer-string))))

(defun drover-remote-test-bytes (file)
  "Return FILE's bytes."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(ert-deftest drover-remote-test-conversation ()
  "A peer reads what was said in a conversation there, and follows what is appended."
  (drover-remote-test-cloning
    (let* ((agent-claude (expand-file-name "agent-claude" dir))
           (there (expand-file-name "work/alpha" dir))
           (id drover-remote-test--capybara)
           (file (let ((drover-claude-code-home agent-claude))
                   (drover-fixture-claude id there :prompt "Teach the capybara to swim"
                                          :reply "The capybara swims now")))
           (messages nil)
           (drover-remote-conversation-functions
            (list (lambda (_peer message) (push message messages)))))
      (drover-remote-test-clone-start dir "read" (concat "DROVER_AGENT_CLAUDE=" agent-claude))
      (should (member "conv" (drover-remote--peer-caps (drover-remote--peer "agent"))))
      (let* ((session (drover-remote-test-engine-session 'claude-code id))
             (key (drover-remote--wire-key session))
             (peer (drover-remote--peer "agent")))
        (pcase-let ((`(,page ,error) (drover-remote--wait peer (list :op "cv" :key key :n 50) 10)))
          (should-not error)
          (should (equal (plist-get page :eng) "claude-code"))
          (let ((texts (mapcar (lambda (entry) (plist-get entry :x)) (plist-get page :e))))
            (should (member "Teach the capybara to swim" texts))
            (should (member "The capybara swims now" texts)))
          (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "cvs" :id "viewer-cv-1" :key key
                                                                         :from (plist-get page :to)
                                                                         :g (plist-get page :g))
                                                             10)))
            (should-not error)
            (should (eq (plist-get reply :ok) t)))
          (let ((drover-claude-code-home agent-claude))
            (drover-fixture-claude-append file (drover-fixture-claude-user id there 1790000100.0 "And to dive")))
          (drover-remote-test-wait (lambda () messages) 10)
          (let ((cvd (car messages)))
            (should (equal (plist-get cvd :t) "cvd"))
            (should (equal (plist-get cvd :id) "viewer-cv-1"))
            (should (equal (plist-get (aref (plist-get cvd :e) 0) :x) "And to dive"))
            (should (= (plist-get cvd :to) (file-attribute-size (file-attributes file)))))
          ;; Stopped there: nothing more comes.
          (drover-remote--send (drover-remote-test--agent-connection) (list :t "cvc" :id "viewer-cv-1"))
          (drover-remote-test-settle 0.3)
          (setq messages nil)
          (let ((drover-claude-code-home agent-claude))
            (drover-fixture-claude-append file (drover-fixture-claude-user id there 1790000200.0 "Unseen")))
          (drover-remote-test-settle 1.5)
          (should-not messages))
        ;; A session of no engine drover reads tells none.
        (drover-remote-test-command "sessions" :n 1)
        (drover-remote-test-synced 2)
        (pcase-let ((`(,_ ,error) (drover-remote--wait peer (list :op "cv" :key ["fake" "s0"]) 10)))
          (should (string-prefix-p "none:" error)))))))

(ert-deftest drover-remote-test-archived-conversation ()
  "An archived session of another host shows what was said there, whole, earlier pages as asked.
What is appended comes as it is; a session whose engine records nothing
drover reads shows its last turn instead."
  (drover-remote-test-cloning
    (let* ((agent-claude (expand-file-name "agent-claude" dir))
           (there (expand-file-name "work/alpha" dir))
           (id drover-remote-test--capybara)
           (file (let ((drover-claude-code-home agent-claude))
                   (drover-fixture-claude id there :prompt "Teach the capybara to swim"
                                          :reply "The capybara swims now"))))
      (drover-remote-test-clone-start dir "read" (concat "DROVER_AGENT_CLAUDE=" agent-claude))
      (let* ((session (drover-remote-test-engine-session 'claude-code id))
             (archived (let ((copy (drover-copy-record session)))
                         (setf (drover-session-archived copy) (float-time))
                         copy))
             (buffer (save-window-excursion (drover-remote-show archived nil "Archived: it runs no terminal"))))
        (unwind-protect
            (with-current-buffer buffer
              (should (drover-remote-test-wait (lambda () (string-search "The capybara swims now" (buffer-string)))))
              (should (string-search "Conversation" (buffer-string)))
              (should (string-search "Teach the capybara to swim" (buffer-string)))
              (should-not (string-search "Last reply" (buffer-string)))
              ;; Appended there, it comes here, at the end.
              (should (drover-remote-test-wait (lambda () (plist-get drover-remote-conversation--view :stream))))
              (let ((drover-claude-code-home agent-claude))
                (drover-fixture-claude-append file (drover-fixture-claude-user id there 1790000100.0 "And to dive")))
              (should (drover-remote-test-wait (lambda () (string-search "And to dive" (buffer-string))) 10))
              (should (string-suffix-p "And to dive" (string-trim-right (buffer-string))))
              ;; Its stream ends with the connection, and follows on once it is back, what was said meanwhile first.
              (let ((peer (drover-remote--peer "agent"))
                    (stream (plist-get drover-remote-conversation--view :stream)))
                (drover-remote-test-command "drop")
                (drover-remote-test-wait (lambda () (not (eq (drover-remote--peer-state peer) 'open))) 5)
                (let ((drover-claude-code-home agent-claude))
                  (drover-fixture-claude-append file (drover-fixture-claude-user id there 1790000150.0
                                                                                 "And to climb")))
                (should (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open))))
                (should (drover-remote-test-wait (lambda () (string-search "And to climb" (buffer-string))) 10))
                (should-not (equal (plist-get drover-remote-conversation--view :stream) stream)))
              ;; A page of one entry, the earlier ones a button away.
              (let ((drover-remote-conversation-page 1))
                (drover-remote-show archived t)
                (should (drover-remote-test-wait (lambda () (string-search "[Earlier entries]" (buffer-string)))))
                (cl-flet ((said () (substring (buffer-string) (string-search "
Conversation
" (buffer-string)))))
                  (should-not (string-search "The capybara swims now" (said)))
                  (goto-char (point-min))
                  (search-forward "[Earlier entries]")
                  (drover-remote-conversation-earlier)
                  (should (string-match-p "And to dive\n\nYou .*\nAnd to climb" (said))))))
          (kill-buffer buffer)))
      ;; A session of no engine drover reads: its last turn.
      (drover-remote-test-command "sessions" :n 1)
      (drover-remote-test-synced 2)
      (let* ((fake (let ((copy (drover-copy-record (drover-remote-test-session "s0"))))
                     (setf (drover-session-archived copy) (float-time))
                     copy))
             (buffer (save-window-excursion (drover-remote-show fake nil "Archived: it runs no terminal"))))
        (unwind-protect
            (with-current-buffer buffer
              (should (drover-remote-test-wait (lambda () (string-search "Last reply" (buffer-string)))))
              (should-not drover-remote-conversation--view))
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-writes-wait-for-the-peer ()
  "Writes on a task's heading wait, saved, while no holder is connected, and go in order once one is.
One it answered, written or refused, goes; one whose request failed
stays, first, and goes again after a while; past the limit, the oldest
go.  Those an older drover kept by peer are read by task.  The peer
holds the heading once it is connected."
  (require 'drover-remote-writes)
  (drover-test-with-state
    (let ((drover-remote-writes--writes 'unread)
          (drover-remote-writes--sending nil)
          (drover-remote-writes--retries nil)
          (drover-remote-writes-backoff '(0.05))
          (peer (drover-remote--peer-make :name "viewer" :state 'reconnecting :caps '("headings")))
          (asked nil))
      (cl-letf (((symbol-function 'drover-remote--peer) (lambda (name) (and (equal name "viewer") peer)))
                ((symbol-function 'drover-remote--peers) (lambda () (list peer)))
                ;; This host holds no heading; the peer holds it while connected.
                ((symbol-function 'drover-remote-writes--write-here) #'ignore)
                ((symbol-function 'drover-remote-writes--holder)
                 (lambda (_task _for callback)
                   (funcall callback (and (eq (drover-remote--peer-state peer) 'open) "viewer") nil)))
                ((symbol-function 'drover-remote--request)
                 (lambda (_peer message callback &rest _) (push (cons message callback) asked))))
        (drover-remote-writes-tell "T1" "viewer" '(("DROVER_WORKTREE_2" . "/w/2")) "Attempt 2")
        (drover-remote-writes-tell "T1" "viewer" nil "Second")
        (should-not asked)
        ;; Saved: read again as Emacs starts.
        (setq drover-remote-writes--writes 'unread)
        (should (length= (alist-get "T1" (drover-remote-writes--load) nil nil #'equal) 2))
        (setf (drover-remote--peer-state peer) 'open)
        (drover-remote-writes-deliver)
        (should (length= asked 1))
        (should (equal (plist-get (caar asked) :op) "task-write"))
        (should (equal (plist-get (caar asked) :for) "viewer"))
        (should (equal (plist-get (caar asked) :note) "Attempt 2"))
        (should (equal (plist-get (caar asked) :props) [["DROVER_WORKTREE_2" "/w/2"]]))
        ;; Its request failed: it stays, and goes again after a while, the peer still connected.
        (funcall (cdar asked) nil "viewer did not answer in 60s")
        (should (length= asked 1))
        (should (timerp (cadr (assoc "T1" drover-remote-writes--retries))))
        (should (drover-remote-test-wait (lambda () (length= asked 2)) 2))
        (should (equal (plist-get (caar asked) :note) "Attempt 2"))
        ;; Taken: the next goes; refused, it goes too.
        (funcall (cdar asked) (list :ok t) nil)
        (should (length= asked 3))
        (should (equal (plist-get (caar asked) :note) "Second"))
        (funcall (cdar asked) (list :refused "no") nil)
        (should-not (alist-get "T1" (drover-remote-writes--load) nil nil #'equal))
        (setq drover-remote-writes--writes 'unread)
        (should-not (alist-get "T1" (drover-remote-writes--load) nil nil #'equal))
        ;; Version 1 kept them by peer, each naming its task.
        (drover-write-data (drover-remote-writes-file) "Old writes" 1 :writes
                           '(("viewer" (:task "T2" :props (("DROVER_BRANCH_2" . "b")) :note nil)
                              (:task "T3" :props nil :note "Three")
                              (:task "T2" :props nil :note "Two"))))
        (setq drover-remote-writes--writes 'unread)
        (should (equal (drover-remote-writes--load)
                       '(("T2" (:for "viewer" :props (("DROVER_BRANCH_2" . "b")) :note nil)
                          (:for "viewer" :props nil :note "Two"))
                         ("T3" (:for "viewer" :props nil :note "Three")))))
        ;; Past the limit, the oldest go.
        (setq drover-remote-writes--writes nil)
        (setf (drover-remote--peer-state peer) 'closed)
        (let ((drover-remote-writes-limit 2)
              (warned nil))
          (cl-letf (((symbol-function 'drover-warn) (lambda (&rest _) (setq warned t))))
            (dotimes (index 3)
              (drover-remote-writes-tell "T1" "viewer" nil (format "n%d" index))))
          (should warned)
          (should (equal (mapcar (lambda (write) (plist-get write :note))
                                 (alist-get "T1" (drover-remote-writes--load) nil nil #'equal))
                         '("n1" "n2"))))))))

(ert-deftest drover-remote-test-writes-in-order ()
  "The writes on a task's heading go one at a time, in the order they were made.
However their delivery starts: as each is told, as a peer connects, as
a retry is due; a holder found takes them all in turn, and this host,
holding the heading later, those after."
  (require 'drover-remote-writes)
  (drover-test-with-state
    (let ((drover-remote-writes--writes 'unread)
          (drover-remote-writes--sending nil)
          (drover-remote-writes--retries nil)
          (drover-remote-writes-backoff '(0.05))
          (peer (drover-remote--peer-make :name "viewer" :state 'open :caps '("task" "fanout" "headings")))
          (here nil)
          (written nil)
          (pending nil)
          (sent nil)
          (flying 0)
          (most 0))
      (cl-flet ((answer (reply &optional error)
                  ;; The oldest request in flight is answered.
                  (let ((entry (car (last pending))))
                    (setq pending (butlast pending))
                    (funcall (cdr entry) reply error)))
                (ops () (mapcar (lambda (entry) (plist-get (car entry) :op)) pending)))
        (cl-letf (((symbol-function 'drover-remote--peer) (lambda (name) (and (equal name "viewer") peer)))
                  ((symbol-function 'drover-remote--peers) (lambda () (list peer)))
                  ((symbol-function 'drover-remote-writes--tasks-p) (lambda () t))
                  ((symbol-function 'drover-task-write)
                   (lambda (_task _properties note &rest _) (when here (push note written) t)))
                  ((symbol-function 'drover-remote--request)
                   (lambda (_peer message callback &rest _)
                     (setq most (max most (cl-incf flying)))
                     (when (equal (plist-get message :op) "task-write")
                       (push (plist-get message :note) sent))
                     (push (cons message (lambda (reply error) (cl-decf flying) (funcall callback reply error)))
                           pending))))
          (drover-remote-writes-tell "T1" "viewer" nil "n1")
          (should (equal (ops) '("heading")))
          ;; Told, or a peer connecting, while the holder is looked for: nothing more is asked.
          (drover-remote-writes-tell "T1" "viewer" nil "n2")
          (drover-remote-writes-deliver)
          (drover-remote-writes-tell "T1" "viewer" nil "n3")
          (should (length= pending 1))
          (answer (list :held t))
          (should (equal (ops) '("task-write")))
          (drover-remote-writes-deliver)
          (drover-remote-writes-tell "T1" "viewer" nil "n4")
          (should (length= pending 1))
          ;; Its request failed: a retry waits, and a peer connecting first starts the one delivery.
          (answer nil "lost")
          (should (timerp (cadr (assoc "T1" drover-remote-writes--retries))))
          (drover-remote-writes-deliver)
          (should (equal (ops) '("heading")))
          (drover-remote-test-settle 0.2)
          (should (length= pending 1))
          (answer (list :held t))
          (dotimes (_ 4)
            (should (equal (ops) '("task-write")))
            (answer (list :ok t)))
          (should-not pending)
          (should-not (drover-remote-writes--next "T1"))
          ;; Held here now: written here, nothing asked.
          (setq here t)
          (drover-remote-writes-tell "T1" "viewer" nil "n5")
          (drover-remote-test-settle 0.2)
          (should-not pending)
          (should (equal (reverse sent) '("n1" "n1" "n2" "n3" "n4")))
          (should (equal written '("n5")))
          (should (= most 1)))))))

(ert-deftest drover-remote-test-conversation-entries ()
  "Entries another host sends are checked and bounded, and drawn by kind."
  (require 'drover-remote-conversation)
  (should-not (drover-conversation-checked-entry '(:y "nonsense" :x "a")))
  (should-not (drover-conversation-checked-entry "text"))
  (let ((entry (drover-conversation-checked-entry (list :i "12" :y "user" :x (make-string 40000 ?a) :t 1.5))))
    (should (equal (plist-get entry :y) "user"))
    (should (<= (length (plist-get entry :x)) 32001)))
  (let ((patch (drover-conversation-checked-entry '(:i "3" :y "patch" :f "a.el" :st "bogus" :a 2 :d -1 :h "@@ -1 +1 @@\n-a\n+b"))))
    (should (equal (plist-get patch :st) "modified"))
    (should (equal (plist-get patch :d) 0))
    (let ((text (drover-remote-conversation-entry-text patch nil)))
      (should (string-search "± a.el" text))
      (should (eq (get-text-property (string-search "+b" text) 'face text) 'diff-added))))
  (let* ((result (drover-conversation-checked-entry
                  (list :y "res" :c "1" :x (mapconcat #'number-to-string (number-sequence 1 10) "\n") :er t)))
         (text (drover-remote-conversation-entry-text result nil)))
    (should (string-search "… 4 more lines" text))
    (should (eq (get-text-property (string-search "1" text) 'face text) 'error)))
  ;; A reply after a reply gets no heading again.
  (let ((reply (drover-conversation-checked-entry '(:y "text" :x "Hello"))))
    (should (string-search "Agent" (drover-remote-conversation-entry-text reply "user")))
    (should-not (string-search "Agent" (drover-remote-conversation-entry-text reply "text")))))

(ert-deftest drover-remote-test-clone-claude-here ()
  "A Claude Code conversation of another host is cloned here, in a directory of this host, its origin noted, then resumed."
  (drover-remote-test-cloning
    (let* ((agent-claude (expand-file-name "agent-claude" dir))
           (there (expand-file-name "work/alpha" dir))
           (id drover-remote-test--capybara)
           (source (let ((drover-claude-code-home agent-claude))
                     (drover-fixture-claude id there :prompt "Teach the capybara to swim"
                                            :reply "The capybara swims now" :filler 700000
                                            :subagents '(("agent-a1" "Look around" "Explore")))))
           (here (file-name-as-directory (expand-file-name "clones/alpha" home)))
           (opened nil))
      (make-directory here t)
      (drover-remote-test-clone-start dir "read" (concat "DROVER_AGENT_CLAUDE=" agent-claude))
      (let ((session (drover-remote-test-engine-session 'claude-code id)))
        (should session)
        (should (drover-clone-p session))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "viewer"))
                  ((symbol-function 'read-directory-name) (lambda (&rest _) here))
                  ((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation))))
          (drover-clone session))
        (should (equal opened (list :engine 'claude-code :id id :host nil)))
        ;; Its transcript where Claude Code resumes it here, its records
        ;; naming this host's directory, nothing else changed; its
        ;; subagents beside it.
        (let ((file (drover-fixture-claude-file id here)))
          (should (file-exists-p file))
          (should (equal (drover-remote-test-bytes file)
                         (drover-remote-test-rewritten source there (drover-claude-code--record-directory here))))
          (should (file-exists-p (expand-file-name (concat id "/subagents/agent-a1.jsonl") (file-name-directory file))))
          (should (file-exists-p (expand-file-name (concat id "/subagents/agent-a1.meta.json") (file-name-directory file)))))
        (should (equal (drover-remote-clone-origin (drover-session-create :engine 'claude-code :engine-id id))
                       (concat "agent-session://agent/claude-code/" id)))
        ;; Its owner forgot what it exported.
        (drover-remote-test-wait (lambda () (zerop (plist-get (drover-remote-test-command "clone-state") :exports))))
        (should (zerop (plist-get (drover-remote-test-command "clone-state") :exports)))
        (should (zerop (hash-table-count drover-remote--clones)))
        ;; Once only: a conversation recorded here is not replaced.
        (setq opened nil)
        (let ((said nil))
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "viewer"))
                    ((symbol-function 'read-directory-name) (lambda (&rest _) here))
                    ((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation)))
                    ((symbol-function 'drover-message) (lambda (format &rest args) (push (apply #'format format args) said))))
            (drover-clone session))
          (should-not opened)
          (should (seq-find (lambda (line) (string-match-p "recorded this conversation here already" line)) said)))))))

(ert-deftest drover-remote-test-clone-claude-there ()
  "A Claude Code conversation of this host is cloned to a peer granting full access, in its directory, then opened there."
  (drover-remote-test-cloning
    (let* ((id drover-remote-test--build)
           (here (expand-file-name "work/beta" home))
           (source (drover-fixture-claude id here :prompt "Fix the build" :reply "It builds"))
           (target (file-name-as-directory (expand-file-name "agent-target" dir)))
           (record (drover-session-create :backend 'fake :id "local-1" :title "Fix the build"
                                          :directory (file-name-as-directory here)
                                          :engine 'claude-code :engine-id id))
           (opened nil))
      (make-directory target t)
      (drover-remote-test-clone-start dir "full" "DROVER_AGENT_CLAUDE=here")
      (should (equal (mapcar #'car (drover-remote--clone-targets record)) '("agent")))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "agent"))
                ((symbol-function 'read-string) (lambda (&rest _) target))
                ((symbol-function 'drover-open) (lambda (session &rest _) (setq opened session))))
        (drover-clone record))
      ;; There, where Claude Code resumes it, listed there, opened here through it.
      (let* ((agent-home (plist-get (drover-remote-test-command "claude-home") :home))
             (file (let ((drover-claude-code-home agent-home)) (drover-fixture-claude-file id target))))
        (should (file-exists-p file))
        (should (equal (drover-remote-test-bytes file)
                       (drover-remote-test-rewritten source here (drover-claude-code--record-directory target)))))
      (should opened)
      (should (equal (drover-session-host opened) "agent"))
      (should (equal (drover-session-engine-id opened) id))
      ;; There, its origin is this host's conversation.
      (should (string-search (concat "agent-session://viewer/claude-code/" id)
                             (with-temp-buffer
                               (insert-file-contents (expand-file-name "agent/state/clones.eld" dir))
                               (buffer-string))))
      (should (zerop (hash-table-count drover-remote--exports))))))

(ert-deftest drover-remote-test-clone-needs-full-access ()
  "Cloning to a peer needs full access there, whatever this host asks."
  (drover-remote-test-cloning
    (let* ((id drover-remote-test--build)
           (here (expand-file-name "work/beta" home))
           (record (progn (drover-fixture-claude id here)
                          (drover-session-create :backend 'fake :id "local-1" :title "Fix the build"
                                                 :directory (file-name-as-directory here)
                                                 :engine 'claude-code :engine-id id))))
      (drover-remote-test-clone-start dir "act" "DROVER_AGENT_CLAUDE=here")
      (should-not (drover-remote--clone-targets record))
      (should-not (drover-clone-p record))
      (should (string-match-p "full access" (drover-remote--clone-why-not record)))
      (should-error (drover-clone record) :type 'user-error)
      ;; Asked all the same, it refuses.
      (pcase-let ((`(,_reply ,error) (drover-remote--wait (drover-remote--peer "agent")
                                                          (list :op "clone-where" :directory here) 10)))
        (should (string-match-p "not full" error)))
      (pcase-let ((`(,_reply ,error)
                   (drover-remote--wait (drover-remote--peer "agent")
                                        (list :op "clone" :target dir :x "viewer-x-1" :engine "claude-code"
                                              :id id :parts (vector (vector (concat id ".jsonl") 10)))
                                        10)))
        (should (string-match-p "not full" error)))
      (should (zerop (plist-get (drover-remote-test-command "clone-state") :clones))))))

(ert-deftest drover-remote-test-clone-codex-here ()
  "A Codex conversation of another host is cloned here: its rollout among this host's, its directory rewritten."
  (drover-remote-test-cloning
    (let* ((agent-codex (expand-file-name "agent-codex" dir))
           (there (expand-file-name "work/gamma" dir))
           (id "019a0000-0000-7000-8000-000000000001")
           (source (let ((drover-codex-home agent-codex))
                     (drover-fixture-codex id there :prompt "Find the axolotl")))
           (here (file-name-as-directory (expand-file-name "clones/gamma" home)))
           (opened nil))
      (make-directory here t)
      (drover-remote-test-clone-start dir "read" (concat "DROVER_AGENT_CODEX=" agent-codex))
      (let ((session (drover-remote-test-engine-session 'codex id)))
        (should session)
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "viewer"))
                  ((symbol-function 'read-directory-name) (lambda (&rest _) here))
                  ((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation))))
          (drover-clone session))
        (should (equal opened (list :engine 'codex :id id :host nil)))
        (let ((file (drover-fixture-codex-file id 1790000000.0)))
          (should (file-exists-p file))
          (should (equal (drover-codex-rollout-file id) file))
          (should (equal (drover-remote-test-bytes file)
                         (drover-remote-test-rewritten source there (drover-codex--record-directory here))))
          (should (equal (drover-codex-session-directory id)
                         (file-name-as-directory (drover-codex--record-directory here)))))))))

(ert-deftest drover-remote-test-clone-opencode-here ()
  "An OpenCode session of another host is cloned into this host's service, under the directory the peer's table maps."
  (drover-remote-test-cloning
    (require 'drover-fake-opencode)
    (require 'opencode)
    (skip-unless (fboundp 'opencode-service-register))
    (let* ((mine (file-name-as-directory (expand-file-name "mine" home)))
           (service-dir (file-name-as-directory (expand-file-name "viewer-service" dir)))
           (opened nil))
      (make-directory (expand-file-name "project" mine) t)
      (make-directory service-dir t)
      (let ((opencode-service-registration-file (drover-fake-opencode-start service-dir))
            (opencode-command "drover-test-no-opencode")
            (opencode-notification-os-filter nil))
        (unwind-protect
            (progn
              (let ((process-environment (append '("DROVER_AGENT_OPENCODE=1" "DROVER_AGENT_ACCESS=read")
                                                 process-environment)))
                (drover-remote-test-connect (drover-remote-test-start-agent dir)
                                            :directories `(("C:/Users/agent/" . ,mine))))
              (drover-remote-test-command "oc-add" :sessions [["ses_a" "Agent work"]])
              (drover-remote-test-command "oc-turn" :id "ses_a" :text "the capybara dives")
              (let ((session (drover-remote-test-wait (lambda () (drover-remote-test-oc-session "ses_a")))))
                (should session)
                (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "viewer"))
                          ((symbol-function 'read-directory-name) (lambda (_prompt default &rest _) default))
                          ((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation))))
                  (drover-clone session))
                (should (equal opened (list :engine 'opencode :id "ses_a" :host nil)))
                ;; In this host's service, its messages all, run where the table maps.
                (let ((info (gethash "ses_a" drover-fake-opencode--sessions)))
                  (should info)
                  ;; Spelt as a service takes a location, its drive upper case on Windows.
                  (should (equal (alist-get 'directory (alist-get 'location info))
                                 (drover-remote--oc-clone-directory (expand-file-name "project" mine))))
                  (should (equal (alist-get 'title info) "Agent work"))
                  (should (seq-find (lambda (message) (equal (alist-get 'text message) "the capybara dives"))
                                    (gethash "ses_a" drover-fake-opencode--messages))))
                ;; Not twice.
                (setq opened nil)
                (let ((said nil))
                  (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "viewer"))
                            ((symbol-function 'read-directory-name) (lambda (_prompt default &rest _) default))
                            ((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation)))
                            ((symbol-function 'drover-message) (lambda (format &rest args) (push (apply #'format format args) said))))
                    (drover-clone session))
                  (should-not opened)
                  (should (seq-find (lambda (line) (string-match-p "has this session already" line)) said)))))
          (drover-fake-opencode-stop)
          (when (fboundp 'opencode--service-reset)
            (ignore-errors (opencode--service-reset (opencode-service-get nil)))))))))

(ert-deftest drover-remote-test-clone-link-drops ()
  "A clone whose link drops fails, saying so, its staged files removed; its owner forgets the export later."
  (drover-remote-test-cloning
    (let* ((agent-claude (expand-file-name "agent-claude" dir))
           (id drover-remote-test--capybara)
           (here (file-name-as-directory (expand-file-name "clones/alpha" home)))
           (outcome nil))
      (let ((drover-claude-code-home agent-claude))
        (drover-fixture-claude id (expand-file-name "work/alpha" dir) :filler (* 8 1024 1024)))
      (make-directory here t)
      (drover-remote-test-clone-start dir "read" (concat "DROVER_AGENT_CLAUDE=" agent-claude))
      (let* ((peer (drover-remote--peer "agent"))
             (session (drover-remote-test-engine-session 'claude-code id))
             (description (drover-remote--clone-description
                           (car (drover-remote--wait peer (list :op "clone-export"
                                                                :key (drover-remote--wire-key session))
                                                     20))))
             (xid (drover-remote--clone-receive peer description here
                                                (lambda (id why) (setq outcome (or id why)))))
             (staging (plist-get (gethash xid drover-remote--clones) :staging)))
        (should (file-directory-p staging))
        (drover-remote-test-wait (lambda () (> (plist-get (gethash xid drover-remote--clones) :received) 0)))
        (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
        (drover-remote-test-wait (lambda () outcome))
        (should (string-match-p "ended" outcome))
        (should-not (file-exists-p staging))
        (should (zerop (hash-table-count drover-remote--clones)))
        (should-not (file-exists-p (drover-fixture-claude-file id here)))))))

;;;; New sessions on other hosts

(defun drover-remote-test-mkdir (name &optional file text)
  "Have the agent make the directory NAME of its own, FILE in it holding TEXT; return it."
  (plist-get (apply #'drover-remote-test-command "mkdir" :name name (and file (list :file file :text text)))
             :directory))

(defun drover-remote-test-target (backend)
  "Return the new session of BACKEND the agent starts, as the prompt offers it."
  (seq-find (lambda (target) (eq (plist-get target :backend) backend))
            (drover-remote--prompt-targets 10)))

(ert-deftest drover-remote-test-new-terminal ()
  "A session started on another host, its front end running terminals: in no window there, its prompt handed to it, mirrored here."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let* ((work (drover-remote-test-mkdir "work"))
           (target (drover-remote-test-target 'fake)))
      (should target)
      (should (equal (plist-get target :host) "agent"))
      (should (equal (plist-get target :host-label) "agent"))
      (should (equal (plist-get target :label) "Fake session"))
      ;; Its engine's agents, models and defaults there, as it tells them.
      (let* ((engines (plist-get (drover-remote-catalog "agent" nil work 10) :engines))
             (fake (alist-get 'fake engines))
             (default (plist-get fake :default)))
        (should (equal (plist-get fake :agents) '("build" "plan")))
        (should (equal (mapcar #'drover-model-id (plist-get fake :models)) '("fast-1" "deep-2")))
        (should (equal (drover-model-label (car (plist-get fake :models))) "FakeCo: Fast 1"))
        (should (equal (drover-model-variants (car (plist-get fake :models))) '((low :effort "low") (high :effort "high"))))
        (should (equal (drover-model-engines (car (plist-get fake :models))) '(fake)))
        (should (equal (plist-get default :agent) "build"))
        (should (equal (drover-model-id (plist-get default :model)) "fast-1"))
        (should (eq (plist-get default :variant) 'high))
        ;; Asked once, kept.
        (should (eq (drover-remote-catalog "agent" nil work) (drover-remote-catalog "agent" nil work)))
        ;; A directory missing there starts nothing.
        (should (string-match-p "no directory"
                                (cadr (should-error (drover-remote-start "agent" target (concat work "nowhere/")
                                                                         "Hello" nil #'ignore)
                                                    :type 'user-error))))
        (save-window-excursion
          (delete-other-windows)
          (let ((result (drover-remote-start "agent" target work "Hello new"
                                             (list :agent "plan" :model (cadr (plist-get fake :models))
                                                   :variant 'max :title "Started here")
                                             #'ignore)))
            (should (equal (plist-get result :key) '(fake . "new1")))
            (should (equal (plist-get result :title) "Started here"))
            (should (equal (plist-get result :eid) "new1"))
            ;; Started there through its backend, in no window, its prompt handed to it.
            (should (equal (drover-remote-test-calls "create")
                           (list (list "create" work "fake plan deep-2 max Started here hidden"))))
            (should (equal (drover-remote-test-calls "prompt") '(("prompt" "new1" "Hello new"))))
            (should-not (seq-find (lambda (name) (string-match-p "fake terminal" name))
                                  (plist-get (drover-remote-test-command "windows") :windows)))
            ;; Opened here once listed: its terminal mirrored.
            (should (drover-remote-open-started "agent" result))
            (let ((mirror (drover-remote-test-opened)))
              (should (equal (buffer-local-value 'drover-remote--mirror-kind mirror) "terminal"))
              (drover-remote-test-live mirror)
              (kill-buffer mirror))))
        (should (member "new" (mapcar (lambda (event) (aref event 0))
                                      (plist-get (drover-remote-test-command "history" :peer "viewer") :events))))))))

(ert-deftest drover-remote-test-start-later ()
  "An agent starts a session on another host without waiting, the target and options chosen from what that host offers."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let* ((work (drover-remote-test-mkdir "work"))
           (outcome nil)
           (seen nil)
           (choose (lambda (target catalog)
                     (setq seen (list target catalog))
                     (list :agent "plan" :model (cadr (plist-get catalog :models)) :variant 'max
                           :title "For an agent"))))
      (should (equal (drover-remote-peer-named "AGENT") "agent"))
      (should-not (drover-remote-peer-named "mars"))
      (cl-flet ((start (directory harness)
                  (setq outcome nil)
                  (drover-remote-start-later "agent" directory nil harness nil choose "Hello agent"
                                             (lambda (result) (setq outcome result)))
                  (drover-remote-test-wait (lambda () outcome) 20)
                  outcome))
        (let ((result (start work 'fake)))
          (should (equal (plist-get result :key) '(fake . "new1")))
          (should (equal (plist-get result :directory) work))
          (should (eq (plist-get result :backend) 'fake))
          (should (eq (plist-get (car seen) :engine) 'fake))
          (should (equal (mapcar #'drover-model-id (plist-get (cadr seen) :models)) '("fast-1" "deep-2")))
          (should (equal (drover-remote-test-calls "create")
                         (list (list "create" work "fake plan deep-2 max For an agent hidden"))))
          (should (equal (drover-remote-session-key "agent" (plist-get result :key)) '(remote:agent fake . "new1"))))
        ;; Without a directory, where a session starts there: its home here.
        (should (equal (plist-get (start nil 'fake) :directory)
                       (drover-remote--peer-directory-name (plist-get (drover-remote-catalog "agent" nil nil 10) :home))))
        ;; Refused, as failures, never signals.
        (should (string-match-p "no directory" (plist-get (start (concat work "nowhere/") 'fake) :failure)))
        (should (string-match-p "starts no such session; it starts fake" (plist-get (start work 'nosuch) :failure)))
        (should (string-match-p "not an absolute directory" (plist-get (start "relative/dir" 'fake) :failure)))
        (setq choose (lambda (_target _catalog) "No model x is offered"))
        (should (equal (plist-get (start work 'fake) :failure) "No model x is offered"))))))

(ert-deftest drover-remote-test-new-tells-who-picked ()
  "A session started on another host is told whether the user picked what it runs; a phone, telling nothing, did."
  (let* ((target '(:backend fake :engine fake :label "Fake session"))
         (model (drover-test-model "deep-2" :engines '(fake)))
         (picked (lambda (options &optional untold)
                   ;; Through the message, as the other host reads it.
                   (let ((message nil))
                     (cl-letf (((symbol-function 'drover-remote--label) (lambda (_) "agent"))
                               ((symbol-function 'drover-remote--action-id) (lambda (_) "1"))
                               ((symbol-function 'drover-remote--startable) (lambda () (list target)))
                               ((symbol-function 'drover-remote--request)
                                (lambda (_peer request &rest _) (setq message request))))
                       (drover-remote--new nil target temporary-file-directory nil options #'ignore)
                       (when untold (cl-remf message :picked))
                       (let ((args (drover-remote--new-args message)))
                         (should (equal (drover-model-id (plist-get args :model)) "deep-2"))
                         (plist-get args :picked)))))))
    (should (funcall picked (list :model model :picked t)))
    (should-not (funcall picked (list :model model)))
    (should (funcall picked (list :model model) t))))

(ert-deftest drover-remote-test-new-opencode ()
  "A session started on another host's OpenCode service, granting act access, opens in a full buffer through that host."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (let* ((work (drover-remote-test-mkdir "work"))
             (target (drover-remote-test-target 'opencode)))
        (should target)
        (should (equal (plist-get (alist-get 'opencode (plist-get (drover-remote-catalog "agent" nil work 10) :engines))
                                  :agents)
                       '("build")))
        (save-window-excursion
          (let ((result (drover-remote-start "agent" target work "Hello service" nil #'ignore))
                (shown (window-buffer (selected-window))))
            (should (equal (plist-get result :key) '(opencode . "ses_new1")))
            ;; Hidden, it is found once listed, not opened.
            (should (drover-remote-open-started "agent" result t))
            (should (eq (window-buffer (selected-window)) shown))
            (should-not (drover-remote--oc-buffer "agent" '(opencode . "ses_new1")))
            (drover-remote-open-started "agent" result)
            (let ((buffer (drover-remote-test-wait
                           (lambda () (drover-remote--oc-buffer "agent" '(opencode . "ses_new1"))))))
              (should buffer)
              (should (string-prefix-p "*OpenCode@agent" (buffer-name buffer)))
              (drover-remote-test-shows buffer "Echo: Hello service")
              (kill-buffer buffer))))
        (should (equal (drover-remote-test-calls "create") (list (list "create" work "opencode - - - - hidden"))))
        (should (equal (drover-remote-test-calls "prompt") '(("prompt" "ses_new1" "Hello service"))))))))

(ert-deftest drover-remote-test-new-directories ()
  "Another host's directories complete there by name alone; a new session's directory maps this host's there."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (drover-remote-test-command "sessions" :n 2)
    (drover-remote-test-synced 2)
    (let ((root (drover-remote-test-mkdir "tree"))
          (peer (drover-remote--peer "agent")))
      (drover-remote-test-mkdir "tree/alpha" "secret.txt" "the capybara's secret")
      (drover-remote-test-mkdir "tree/beta")
      (drover-remote-test-mkdir "tree" "notes.txt" "not a directory")
      (pcase-let ((`(,reply ,error) (drover-remote--wait peer (list :op "ls" :directory root) 10)))
        (should-not error)
        ;; Its directories, by name: never its files, nor what they hold.
        (should (equal (plist-get reply :dirs) ["alpha" "beta"]))
        (should-not (string-search "capybara" (format "%S" reply)))
        (should-not (string-search "notes" (format "%S" reply))))
      (should (eq (plist-get (car (drover-remote--wait peer (list :op "ls" :directory (concat root "nowhere/")) 10))
                             :missing)
                  t))
      (should (equal (cadr (drover-remote--wait peer (list :op "ls" :directory "relative/") 10)) nil))
      ;; Completed as file names are, on their last component.
      (let ((table (drover-remote--directory-table peer (drover-remote--recent-directories peer))))
        (should (equal (all-completions (concat root "a") table) '("alpha/")))
        (should (equal (try-completion (concat root "b") table) (concat root "beta/")))
        (should (equal (car (completion-boundaries (concat root "al") table nil "")) (length root)))
        ;; Without a directory, where its sessions run.
        (should (equal (all-completions "" table) '("/work/project/"))))
      ;; Read as that host takes it, whatever this one's rules, as a
      ;; Windows host's on macOS: spelt as typed, a drive's slashes forward.
      (pcase-dolist (`(,typed . ,read) '(("C:\\Users\\val\\proj" . "C:/Users/val/proj/")
                                         ("c:/x/" . "c:/x/")
                                         ("/Users/val/x" . "/Users/val/x/")
                                         ("~/x" . "~/x/")))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) typed)))
          (should (equal (drover-remote-read-directory "agent" "Directory: ") read))))
      (dolist (typed '("relative/x" "" "C:relative"))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) typed)))
          (should-error (drover-remote-read-directory "agent" "Directory: ") :type 'user-error)))
      ;; Listed once a while.
      (should (gethash (cons "agent" root) drover-remote--listings))
      ;; Where a directory of this host is there: this host's map, else
      ;; that host's, else the same under its home.
      (let ((mapped (drover-remote--peer-make :name "core" :properties '(:directories (("C:/Users/val/" . "/home/me/"))))))
        (should (equal (drover-remote--there mapped "/home/me/src/proj/") "C:/Users/val/src/proj/"))
        (should-not (drover-remote--there mapped "/elsewhere/")))
      (let ((local (file-name-as-directory (expand-file-name "drover-test-somewhere" "~"))))
        (should (equal (drover-remote-default-directory "agent" local 10) local))))))

(ert-deftest drover-remote-test-new-refused-by-access ()
  "A host granting read access starts nothing for this one: offered nothing here, refused there whatever is asked."
  (drover-remote-test-with nil
    (drover-remote-test-connect (drover-remote-test-start-agent dir))
    (drover-remote-test-wait (lambda () (drover-remote--peer-granted (drover-remote--peer "agent"))))
    (let ((peer (drover-remote--peer "agent")))
      (should (string-match-p "read access" (drover-remote--new-refusal peer)))
      (should-not (drover-remote--prompt-targets))
      (should-not (drover-remote-catalog "agent"))
      (should (string-match-p "read access"
                              (cadr (should-error (drover-remote-start "agent" '(:backend fake :engine fake :label "Fake")
                                                                       dir "x" nil #'ignore)
                                                  :type 'user-error))))
      ;; Asked anyway, past this host's checks: refused there.
      (dolist (message (list (list :op "catalogs")
                             (list :op "ls" :directory dir)
                             (list :op "new" :id "viewer-x-1" :b "fake" :e "fake" :directory dir :text "x")))
        (pcase-let ((`(,reply ,error) (drover-remote--wait peer message 10)))
          (should-not reply)
          (should (string-match-p "read access" error))))
      (should-not (drover-remote-test-calls "create"))
      (should (member "refused" (mapcar (lambda (event) (aref event 0))
                                        (plist-get (drover-remote-test-command "history" :peer "viewer") :events)))))))

(ert-deftest drover-remote-test-catalog-told-to-prompt ()
  "Another host answering what it starts in a directory has the prompt's pickers show it anew."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let ((work (drover-remote-test-mkdir "work"))
          (told 0))
      (cl-letf (((symbol-function 'drover-prompt-hosts-told) (lambda () (cl-incf told))))
        ;; Asked without waiting, as the target picker asks.
        (should-not (drover-remote-catalog "agent" nil work))
        (drover-remote-test-wait (lambda () (> told 0)))
        (should (= told 1))
        (should (drover-remote-catalog "agent" nil work))))))

(ert-deftest drover-remote-test-new-from-prompt ()
  "The prompt offers another host's new sessions: one that does not start keeps the prompt, one that does takes it and opens."
  (skip-unless (drover-remote-test--ptys-p))
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let* ((fail (drover-remote-test-mkdir "fail"))
           (work (drover-remote-test-mkdir "work"))
           (target (drover-remote-test-target 'fake))
           (buffer (drover-prompt-buffer t)))
      (unwind-protect
          (progn
            (with-current-buffer buffer
              (insert "Hello from the prompt")
              ;; Offered after this host's new sessions, named after its host.
              (let ((names (mapcar #'car (drover-prompt--candidates
                                          nil (append (drover-prompt--new-targets) (drover-prompt--remote :targets))))))
                (should (member "[New Fake session on agent…]" names))))
            (cl-letf (((symbol-function 'drover-prompt-read-target) (lambda (&rest _) target))
                      ((symbol-function 'drover-remote-read-directory) (lambda (&rest _) fail)))
              ;; Failing there: the prompt stays, its host and directory too.
              (with-current-buffer buffer
                (should (string-match-p "the fake front end failed"
                                        (cadr (should-error (drover-prompt-submit) :type 'user-error)))))
              (should (buffer-live-p buffer))
              (should (equal (with-current-buffer buffer (buffer-string)) "Hello from the prompt"))
              (should (equal (buffer-local-value 'drover-prompt-host buffer) "agent"))
              (should (equal (buffer-local-value 'drover-prompt-host-directory buffer) fail))
              (with-current-buffer buffer
                (should (string-search (concat "agent: " fail) (drover-prompt--header-line)))
                ;; What a new session there runs, as that host tells.
                (drover-remote-catalog "agent" nil fail 10)
                (should (equal (plist-get (drover-prompt-effective-options) :agent) "build"))
                (should (equal (drover-model-id (plist-get (drover-prompt-effective-options) :model)) "fast-1"))
                ;; Its agents and models offered, that host's: the choice is
                ;; the logical model, which the host resolves to its own.
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt collection &rest _)
                             (seq-find (lambda (candidate) (string-match-p "Deep 2" candidate))
                                       (all-completions "" collection)))))
                  (drover-prompt-choose-model))
                (should (equal (drover-model-id drover-prompt-picked-model) "fakeco/deep-2"))
                (setq drover-prompt-host-directory work))
              ;; Started: the prompt taken, the session opened.
              (save-window-excursion
                (with-current-buffer buffer
                  (drover-prompt-submit))
                (should-not (buffer-live-p buffer))
                (should (equal (drover-remote-test-calls "prompt") '(("prompt" "new1" "Hello from the prompt"))))
                ;; Started there on the native model, as that host names it.
                (should (string-match-p "\\`fake [^ ]+ deep-2 .* picked\\'"
                                        (nth 2 (car (last (drover-remote-test-calls "create"))))))
                (let ((mirror (window-buffer (selected-window))))
                  (should (equal (buffer-local-value 'drover-remote--mirror-kind mirror) "terminal"))
                  (kill-buffer mirror)))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-new-survives-a-drop ()
  "A session asked of another host whose link drops meanwhile is started there once, its answer coming once connected anew."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let ((slow (drover-remote-test-mkdir "slow"))
          (target (drover-remote-test-target 'fake))
          (peer (drover-remote--peer "agent"))
          (result nil))
      (drover-remote--new peer target slow "Once" nil (lambda (answer) (setq result answer)))
      (drover-remote-test-wait (lambda () (drover-remote-test-calls "create")))
      (spyglass-connection-drop-stream (drover-remote--peer-connection peer))
      (drover-remote-test-wait (lambda () result) 30)
      (should (equal (plist-get result :key) '(fake . "new1")))
      (should (= (length (drover-remote-test-calls "create")) 1))
      (should (equal (drover-remote-test-calls "prompt") '(("prompt" "new1" "Once")))))))

(ert-deftest drover-remote-test-new-owner-gone ()
  "A session asked of another host that goes away meanwhile fails here, saying so."
  (drover-remote-test-with nil
    (drover-remote-test-start-full dir)
    (let ((slow (drover-remote-test-mkdir "slow"))
          (target (drover-remote-test-target 'fake)))
      ;; Its remote layer turned off a moment later, as its Emacs quits.
      (run-at-time 0.3 nil (lambda ()
                             (spyglass-channel-request (drover-remote-test--agent-connection) "drover-test"
                                                       (list :op "quit" :off t) #'ignore 5)))
      (should (string-match-p "closed\\|ended\\|connected"
                              (cadr (should-error (drover-remote-start "agent" target slow "Lost" nil #'ignore)
                                                  :type 'user-error)))))))

(ert-deftest drover-remote-test-models-tell-identity ()
  "Models travel with the identity the same model shares across providers, and the provider serving each.
A peer without this host's aliases nor its engines' names of providers
offers each model once, then its providers apart, as the prompt does."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :providers '(("vendor" . "Vendor")) :default-provider "house")
    (let* ((drover-remote--told-models (make-hash-table :test #'equal))
           (drover-selection-model-aliases '((("gateway" . "opus-latest") . "claude-opus-5-5")))
           (tell (lambda (id &rest properties)
                   (drover-remote--tell-model 'fake (apply #'drover-test-model id properties))))
           (copilot (funcall tell "claude-opus-5.5" :provider-id "copilot" :provider-name "Copilot"))
           (gateway (funcall tell "opus-latest" :provider-id "gateway"))
           (native (funcall tell "claude-opus-5-5" :provider-name "Vendor"))
           (bare (funcall tell "claude-opus-5-5"))
           (own (funcall tell "house-1" :provider-id "acme")))
      ;; One model whatever its providers call it: decimal, hyphenated or aliased here.
      (dolist (told (list copilot gateway native bare))
        (should (equal (plist-get told :lid) "claude-opus-5-5")))
      ;; A model of no known vendor stays its provider's.
      (should (equal (plist-get own :lid) "acme/house-1"))
      ;; Served by its provider; one known by name alone, by its engine's identifier of that name, else its default.
      (should (equal (mapcar (lambda (told) (plist-get told :sp)) (list copilot gateway native bare own))
                     '("copilot" "gateway" "vendor" "house" "acme")))
      ;; Its native names travel as before, and the owner finds it again by them.
      (should (equal (plist-get gateway :id) "opus-latest"))
      (should (equal (plist-get native :p) :false))
      (should (gethash '(fake "gateway" . "opus-latest") drover-remote--told-models))
      ;; Through JSON, as a phone reads it.
      (let ((read (json-parse-string (json-serialize copilot :false-object :false) :object-type 'plist)))
        (should (equal (plist-get read :lid) "claude-opus-5-5"))
        (should (equal (plist-get read :sp) "copilot")))
      (should (member "model-ids" drover-remote-capabilities)))))

(ert-deftest drover-remote-test-new-hostile-catalog ()
  "What a host tells of the sessions it starts is checked and bounded here: hostile values dropped or cut."
  (let* ((long (make-string 500000 ?x))
         (data (list :home long
                     :targets (vector (list :b "fake" :e "fake" :l long) (list :b "Bad Name" :e "x")
                                      "junk" (list :b long :e "fake"))
                     :engines (vector (list :e "fake" :agents (vector long 3 "plan")
                                            :models (vector (list :id long :p 5
                                                                  :v (vector (vector "high" long) (vector "BAD" "x") "junk")
                                                                  :en (vector "fake" "Not One" 7))
                                                            "junk" (list :id ""))
                                            :default (list :a long :m "junk" :v "Not A Symbol"))
                                      (list :e "UPPER"))))
         (decoded (drover-remote--decode-catalog data))
         (fake (alist-get 'fake (plist-get decoded :engines)))
         (model (car (plist-get fake :models))))
    ;; Cut, an ellipsis after.
    (should (<= (length (plist-get decoded :home)) 1025))
    (should (= (length (plist-get decoded :targets)) 1))
    (should (<= (length (plist-get (car (plist-get decoded :targets)) :label)) 81))
    (should (= (length (plist-get decoded :engines)) 1))
    (should (= (length (plist-get fake :agents)) 2))
    (should (<= (length (car (plist-get fake :agents))) 201))
    (should (= (length (plist-get fake :models)) 1))
    (should (<= (length (drover-model-id model)) 201))
    (should-not (drover-model-provider-id model))
    (should (equal (mapcar #'car (drover-model-variants model)) '(high)))
    (should (<= (length (plist-get (cdr (car (drover-model-variants model))) :effort)) 49))
    (should (equal (drover-model-engines model) '(fake)))
    (should (<= (length (plist-get (plist-get fake :default) :agent)) 201))
    (should-not (plist-get (plist-get fake :default) :model))
    (should-not (plist-get (plist-get fake :default) :variant))
    (should-not (drover-remote--decode-catalog "junk"))
    (should-not (drover-remote--decode-model (list :id 5)))))

;;;; Usage

(defconst drover-remote-test--usage-id "33333333-3333-4333-8333-333333333333"
  "The conversation of the agent's Claude Code whose usage is totalled.")

(ert-deftest drover-remote-test-usage ()
  "A peer's usage is its own to total and price, sent as asked: the period's and each session's."
  (require 'drover-usage)
  (drover-remote-test-with nil
    (let ((claude (expand-file-name "agent-claude" dir))
          (directory (expand-file-name "work/alpha/" dir))
          (now (float-time))
          (drover-usage--started nil)
          (drover-usage--claude-index nil)
          (drover-usage--codex-index nil)
          (drover-usage--oc nil)
          (drover-usage--facts nil)
          (drover-usage--remote (make-hash-table :test #'equal))
          (drover-usage-remote-reading-interval 0.3)
          (drover-usage-filter nil)
          (drover-usage-changed-hook nil)
          (id drover-remote-test--usage-id))
      (let ((drover-claude-code-home claude))
        (let ((file (drover-fixture-claude id directory :start (- now 100))))
          (cl-flet ((reply (time message usage)
                      (drover-fixture-claude-assistant id directory time "Done." :message message
                                                       :usage (apply #'drover-fixture-claude-usage usage))))
            (drover-fixture-claude-append
             file
             (reply (- now 50) "msg_1" '(:input 10 :minutes 100 :read 1000 :output 50))
             (reply (- now 49) "msg_1" '(:input 10 :minutes 100 :read 1000 :output 70))
             (reply (- now 40) "msg_2" '(:input 5 :hour 200 :read 2000 :output 30))))))
      (let ((process-environment (append (list (concat "DROVER_AGENT_CLAUDE=" claude) "DROVER_AGENT_CODEX=here")
                                         process-environment)))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (should (member "agent" (drover-usage--remote-hosts)))
      ;; The period's totals, priced there at drover's estimate of Opus.
      (let ((cost (/ (+ 2925 3775) 1e6))
            (total nil))
        (drover-remote-test-wait
         (lambda ()
           (let ((entry (gethash '("agent" . all) drover-usage--remote)))
             (setq total (plist-get (drover-usage-report 'all 'session 'model) :total))
             (and entry (plist-get entry :facts) (not (plist-get entry :reading))
                  (= (drover-usage-sum-output total) 100))))
         30)
        (should (equal (list (drover-usage-sum-input total) (drover-usage-sum-output total)
                             (drover-usage-sum-read total) (drover-usage-sum-write total))
                       '(15 100 3000 300)))
        (should (< (abs (- (drover-usage-sum-cost total) cost)) 1e-9))
        (let ((group (car (plist-get (drover-usage-report 'all 'host nil) :groups))))
          (should (equal (car group) "agent")))
        ;; Each session's, for the list.
        (drover-remote-test-wait
         (lambda ()
           (drover-changed-now)
           (seq-find (lambda (session) (equal (drover-session-engine-id session) id))
                     (drover-remote-test-remote))))
        (let ((session (seq-find (lambda (session) (equal (drover-session-engine-id session) id))
                                 (drover-remote-test-remote)))
              (sum nil))
          (should session)
          (drover-remote-test-wait (lambda () (setq sum (drover-usage-session-totals session))) 30)
          (should sum)
          (should (= (drover-usage-sum-output sum) 100))
          (should (< (abs (- (drover-usage-sum-cost sum) cost)) 1e-9)))))))

;;;; Prompts

(ert-deftest drover-remote-test-prompts ()
  "A peer reads the prompts its user sent from its own engines, and sends them as asked."
  (require 'drover-prompts)
  (drover-remote-test-with nil
    (let* ((claude (expand-file-name "agent-claude" dir))
           (directory (expand-file-name "work/alpha/" dir))
           (now (float-time))
           (id drover-remote-test--usage-id)
           ;; This host's own homes are empty.
           (drover-claude-code-home (expand-file-name "viewer-claude" dir))
           (drover-prompts-engines '(claude-code))
           (drover-prompts-ignore-regexps nil)
           (drover-prompts-ignore-directories nil)
           (result nil))
      (let ((drover-claude-code-home claude))
        (let ((file (drover-fixture-claude id directory :start (- now 100) :prompt "Fix the login redirect")))
          (drover-fixture-claude-append file (drover-fixture-claude-user id directory (- now 50) "Now add a test"))))
      (with-environment-variables (("DROVER_AGENT_CLAUDE" claude))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (should (equal (drover-remote-hosts) '(("agent" "agent" ready))))
      (drover-prompts-gather (- now 3600) (+ now 60) (lambda (value) (setq result value)) 30)
      (drover-remote-test-wait (lambda () result) 40)
      (should result)
      (should (equal (mapcar (lambda (prompt) (list (plist-get prompt :host) (plist-get prompt :engine)
                                                    (plist-get prompt :id) (plist-get prompt :text)))
                             (plist-get result :prompts))
                     `(("agent" claude-code ,id "Fix the login redirect")
                       ("agent" claude-code ,id "Now add a test"))))
      (should (equal (plist-get (car (plist-get result :prompts)) :directory) directory))
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :status) (plist-get host :count)))
                             (plist-get result :hosts))
                     '((nil ok 0) ("agent" ok 2)))))))

(ert-deftest drover-remote-test-prompts-left-out ()
  "A peer leaves out the prompts its own queue sent, and tells how many."
  (require 'drover-prompts)
  (drover-remote-test-with nil
    (let* ((claude (expand-file-name "agent-claude" dir))
           (directory (expand-file-name "work/alpha/" dir))
           (now (float-time))
           (id drover-remote-test--usage-id)
           (drover-claude-code-home (expand-file-name "viewer-claude" dir))
           (drover-prompts-engines '(claude-code))
           (drover-prompts-ignore-regexps nil)
           (drover-prompts-ignore-directories nil)
           (result nil))
      (let ((drover-claude-code-home claude))
        (let ((file (drover-fixture-claude id directory :start (- now 100) :prompt "Fix the login redirect")))
          (drover-fixture-claude-append file (drover-fixture-claude-user id directory (- now 50) "Check the build again"))))
      ;; The agent's queue sent the second, a run of a recurring prompt.
      (drover-fixture-write
       (expand-file-name "agent/state/schedule-runs.jsonl" dir)
       (list (concat (json-serialize
                      (list :t (- now 51) :id "job-1" :series "rec-1" :kind "copy" :status "sent"
                            :link (concat "agent-session:claude-code/" id) :title "Alpha"
                            :when "a run of a recurring prompt" :prompt "Check the build again" :sent (- now 51)))
                     "\n")))
      (with-environment-variables (("DROVER_AGENT_CLAUDE" claude))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-prompts-gather (- now 3600) (+ now 60) (lambda (value) (setq result value)) 30)
      (drover-remote-test-wait (lambda () result) 40)
      (should result)
      (should (equal (mapcar (lambda (prompt) (plist-get prompt :text)) (plist-get result :prompts))
                     '("Fix the login redirect")))
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :count) (plist-get host :left)))
                             (plist-get result :hosts))
                     '((nil 0 nil) ("agent" 1 ((queue . 1)))))))))

(ert-deftest drover-remote-test-routines ()
  "A peer reads its automations' runs and what their turns cost, and sends them as asked."
  (require 'drover-routines)
  (drover-remote-test-with nil
    (let* ((database (expand-file-name "agent-opencode/opencode.db" dir))
           (now (float-time))
           ;; This host's own OpenCode is empty.
           (drover-opencode-database (expand-file-name "viewer-opencode/opencode.db" dir))
           (drover-schedule--queue (drover-schedule--queue-make :loaded t))
           (drover-state-directory (expand-file-name "viewer-state/" dir))
           (result nil))
      (make-directory (file-name-directory database) t)
      (let ((db (sqlite-open database)))
        (dolist (statement
                 '("CREATE TABLE session_v2 (id text PRIMARY KEY, parent_id text, directory text, title text, time_created integer, time_archived integer)"
                   "CREATE TABLE session_message (id text PRIMARY KEY, session_id text NOT NULL, type text NOT NULL, seq integer, time_created integer NOT NULL, data text NOT NULL)"
                   "CREATE TABLE session_part (message_id text, session_id text, ordinal integer, type text, data text)"
                   "CREATE TABLE automation (id text PRIMARY KEY, session_id text, directory text NOT NULL, name text NOT NULL, \"trigger\" text NOT NULL, action text NOT NULL, status text NOT NULL, next_due_at integer, expires_at integer, run_count integer NOT NULL, time_created integer NOT NULL, time_updated integer NOT NULL)"
                   "CREATE TABLE automation_run (id text PRIMARY KEY, automation_id text NOT NULL, run integer, name text NOT NULL, action_type text NOT NULL, \"trigger\" text, due_at integer, time_started integer NOT NULL, time_ended integer, manual integer DEFAULT false NOT NULL, outcome text NOT NULL, output text, session_id text, message_id text, state_changed integer)"))
          (sqlite-execute db statement))
        (let ((ms (lambda (time) (round (* 1000 time)))))
          (sqlite-execute db "INSERT INTO session_v2 VALUES ('ses_w', NULL, '/work', 'Build', ?, NULL)" (list (funcall ms (- now 600))))
          (sqlite-execute db "INSERT INTO automation VALUES ('aut_w', 'ses_w', '/work', 'Watchdog', '{\"type\":\"every\",\"every\":\"30 minutes\"}', '{\"type\":\"prompt\",\"prompt\":\"Check\",\"to\":{\"session\":\"ses_w\"}}', 'active', NULL, NULL, 1, ?, ?)"
                          (list (funcall ms (- now 600)) (funcall ms now)))
          (sqlite-execute db "INSERT INTO automation_run VALUES ('aur_1', 'aut_w', 1, 'Watchdog', 'prompt', NULL, ?, ?, ?, 0, 'fired', 'Prompted ses_w', 'ses_w', 'msg_aut_w_1', NULL)"
                          (list (funcall ms (- now 100)) (funcall ms (- now 100)) (funcall ms (- now 99))))
          (sqlite-execute db "INSERT INTO session_message VALUES ('msg_aut_w_1', 'ses_w', 'user', 1, ?, '{\"type\":\"user\",\"text\":\"Check\"}')"
                          (list (funcall ms (- now 100))))
          (sqlite-execute db "INSERT INTO session_message VALUES ('msg_a', 'ses_w', 'assistant', 2, ?, '{\"type\":\"assistant\",\"model\":{\"id\":\"claude-opus-5-5\",\"providerID\":\"gateway\"},\"tokens\":{\"input\":1,\"output\":2,\"reasoning\":0,\"cache\":{\"read\":3,\"write\":0}},\"cost\":0.25}')"
                          (list (funcall ms (- now 99))))
          (sqlite-execute db "INSERT INTO session_message VALUES ('msg_i', 'ses_w', 'idle', 3, ?, '{\"type\":\"idle\",\"outcome\":\"succeeded\"}')"
                          (list (funcall ms (- now 90))))
          (sqlite-execute db "INSERT INTO session_part VALUES ('msg_a', 'ses_w', 1, 'text', '{\"type\":\"text\",\"text\":\"Nothing changed.\"}')"))
        (sqlite-close db))
      (with-environment-variables (("DROVER_AGENT_OPENCODE_DB" database))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (drover-routines-gather (- now 3600) (+ now 60) (lambda (value) (setq result value)) 30)
      (drover-remote-test-wait (lambda () result) 40)
      (should result)
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :status) (plist-get host :count)))
                             (plist-get result :hosts))
                     '((nil ok 0) ("agent" ok 1))))
      (let* ((routine (car (plist-get result :routines)))
             (run (car (plist-get routine :runs)))
             (turn (plist-get run :turn)))
        (should (equal (list (plist-get routine :host) (plist-get routine :id) (plist-get routine :name)
                             (plist-get routine :trigger))
                       '("agent" "aut_w" "Watchdog" "every 30 minutes")))
        (should (equal (plist-get run :woke) "agent-session:opencode/ses_w"))
        (should (eq (plist-get turn :found) t))
        (should (< (abs (- (plist-get turn :cost) 0.25)) 1e-9))
        (should (equal (plist-get turn :reply) "Nothing changed."))))))

(defmacro drover-remote-test-with-long-prompts (count &rest body)
  "Run BODY connected to an agent whose transcript holds COUNT prompts of the last hour.
The agent waits as the command loop does (DROVER_AGENT_EVENTS), its
heartbeat and this host's `drover-remote-test-quick-heartbeat', and each
prompt it reads takes 5 ms there.  `now' is when the last was sent."
  (declare (indent 1) (debug t))
  `(drover-remote-test-with nil
     (let* ((claude (expand-file-name "agent-claude" dir))
            (directory (expand-file-name "work/alpha/" dir))
            (now (float-time))
            (id drover-remote-test--usage-id)
            (drover-remote-heartbeat drover-remote-test-quick-heartbeat)
            ;; This host's own homes are empty.
            (drover-claude-code-home (expand-file-name "viewer-claude" dir))
            (drover-prompts-engines '(claude-code))
            (drover-prompts-ignore-regexps nil)
            (drover-prompts-ignore-directories nil))
       (let* ((drover-claude-code-home claude)
              (file (drover-fixture-claude id directory :start (- now ,count 10) :prompt "Prompt 0")))
         (apply #'drover-fixture-claude-append file
                (cl-loop for index from 1 below ,count
                         collect (drover-fixture-claude-user id directory (+ (- now ,count) index)
                                                             (format "Prompt %d" index)))))
       (with-environment-variables (("DROVER_AGENT_CLAUDE" claude)
                                    ("DROVER_AGENT_EVENTS" "1")
                                    ("DROVER_AGENT_HEARTBEAT" (format "%s,%s" (car drover-remote-test-quick-heartbeat)
                                                                      (cdr drover-remote-test-quick-heartbeat))))
         (drover-remote-test-connect (drover-remote-test-start-agent dir)))
       (drover-remote-test-command "slow" :feature "drover-prompts" :function "drover-prompts--claude-prompt" :ms 5)
       ,@body)))

(defun drover-remote-test--slowed ()
  "Return what the agent tells of its slowed calls and its readings, a plist."
  (drover-remote-test-command "slowed"))

(ert-deftest drover-remote-test-prompts-link-stays ()
  "A peer reading prompts for seconds past its heartbeat's timeout keeps its link, and answers.
Its reading gives way between slices: Emacs waiting as its command loop
does runs the timers due again and again before it reads its processes,
so that a reading whose next slice is due at once, as it was, kept it
from reading its connection, which its heartbeat dropped."
  (require 'drover-prompts)
  (drover-remote-test-with-long-prompts 1000
    (let* ((peer (drover-remote--peer "agent"))
           (stream (spyglass-connection-process (drover-remote--peer-connection peer)))
           (drops (lambda () (seq-count (lambda (event) (eq (nth 1 event) 'drop))
                                        (drover-remote--peer-history peer))))
           (dropped (funcall drops))
           (result nil))
      (drover-prompts-gather (- now 7200) (+ now 60) (lambda (value) (setq result value)) 90)
      (drover-remote-test-wait (lambda () result) 100)
      (should result)
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :status)
                                                  (plist-get host :count) (plist-get host :message)))
                             (plist-get result :hosts))
                     '((nil ok 0 nil) ("agent" ok 1000 nil))))
      (should (> (plist-get (drover-remote-test--slowed) :calls) 1000))
      ;; Slower than the heartbeat's timeout, on the same stream throughout.
      (should (= (funcall drops) dropped))
      (should (eq (spyglass-connection-process (drover-remote--peer-connection peer)) stream))
      (should (zerop (plist-get (drover-remote-test--slowed) :readings))))))

(ert-deftest drover-remote-test-prompts-reading-stops ()
  "A peer stops reading prompts once this host no longer wants them, and once the stream that asked ends."
  (require 'drover-prompts)
  (drover-remote-test-with-long-prompts 1000
    (let ((peer (drover-remote--peer "agent"))
          (result nil)
          (calls nil))
      (should (member "unask" (drover-remote--peer-caps peer)))
      ;; Stopped here: the peer is told, and stops.
      (let ((stop (drover-prompts-gather (- now 7200) (+ now 60) (lambda (value) (setq result value)) 90)))
        (drover-remote-test-wait (lambda () (> (plist-get (drover-remote-test--slowed) :calls) 20)) 30)
        (should (= (plist-get (drover-remote-test--slowed) :readings) 1))
        (funcall stop))
      ;; Long before it would have read them all.
      (drover-remote-test-wait (lambda () (zerop (plist-get (drover-remote-test--slowed) :readings))) 2)
      (should (zerop (plist-get (drover-remote-test--slowed) :readings)))
      (setq calls (plist-get (drover-remote-test--slowed) :calls))
      (should (< calls 500))
      (drover-remote-test-settle 0.5)
      (should (= (plist-get (drover-remote-test--slowed) :calls) calls))
      (should-not result)
      ;; The stream ends: the peer stops, the request fails here.
      (drover-prompts-gather (- now 7200) (+ now 60) (lambda (value) (setq result value)) 90)
      (drover-remote-test-wait (lambda () (> (plist-get (drover-remote-test--slowed) :calls) (+ calls 20))) 30)
      (drover-remote-test-command "drop")
      (drover-remote-test-wait (lambda () result) 10)
      (should (equal (plist-get (cadr (plist-get result :hosts)) :status) 'failed))
      (drover-remote-test-wait (lambda () (eq (drover-remote--peer-state peer) 'open)))
      (should (zerop (plist-get (drover-remote-test--slowed) :readings)))
      (setq calls (plist-get (drover-remote-test--slowed) :calls))
      (should (< calls 1000))
      (drover-remote-test-settle 0.5)
      (should (= (plist-get (drover-remote-test--slowed) :calls) calls)))))

;;;; Permission prompts

(ert-deftest drover-remote-test-permissions ()
  "A peer reads the permission prompts of its own ledger, and sends them as asked."
  (require 'drover-permissions)
  (drover-remote-test-with nil
    (let* ((ledger (file-name-as-directory (expand-file-name "agent-permissions" dir)))
           (now (float-time))
           (at (lambda (time) (format-time-string "%FT%T.%3NZ" time t)))
           ;; This host's own ledger is empty.
           (drover-permissions-directory (expand-file-name "viewer-permissions/" dir))
           (drover-permissions-engines '(opencode))
           (result nil))
      (make-directory ledger t)
      (with-temp-file (expand-file-name "opencode.jsonl" ledger)
        (insert (json-serialize `((v . 1) (time . ,(funcall at (- now 60))) (event . "asked") (session . "ses_a")
                                  (request . "per_1") (action . "shell") (resources . ["git push"])))
                "\n"
                (json-serialize `((v . 1) (time . ,(funcall at (- now 50))) (event . "replied") (session . "ses_a")
                                  (request . "per_1") (reply . "always")))
                "\n"))
      (with-environment-variables (("DROVER_AGENT_PERMISSIONS" ledger))
        (drover-remote-test-connect (drover-remote-test-start-agent dir)))
      (should (equal (drover-remote-hosts) '(("agent" "agent" ready))))
      (drover-permissions-gather (- now 3600) (+ now 60) (lambda (value) (setq result value)) 30)
      (drover-remote-test-wait (lambda () result) 40)
      (should (equal (mapcar (lambda (prompt) (list (plist-get prompt :host) (plist-get prompt :id)
                                                    (plist-get prompt :action) (plist-get prompt :reply)
                                                    (plist-get prompt :resources)))
                             (plist-get result :permissions))
                     '(("agent" "ses_a" "shell" "always" ("git push")))))
      (should (equal (mapcar (lambda (host) (list (plist-get host :host) (plist-get host :status) (plist-get host :count)))
                             (plist-get result :hosts))
                     '((nil ok 0) ("agent" ok 1)))))))

(ert-deftest drover-remote-test-record-task ()
  "A record tells the task its session serves, as its owner finds it, bounded where it arrives.
The task of a session of another host is then its owner's."
  (skip-unless (drover-remote-test--available-p))
  (drover-test-with-state
    (require 'drover-task)
    (let ((record (drover-session-create :backend 'opencode :id "ses_1" :status 'idle))
          (other (drover-session-create :backend 'opencode :id "ses_2" :status 'idle))
          (decoded nil))
      (cl-letf (((symbol-function 'drover-task-id-of)
                 (lambda (session) (and (equal (drover-session-id session) "ses_1") "H-1"))))
        (should (equal (plist-get (drover-remote-encode-record '(opencode . "ses_1") record) :task) "H-1"))
        ;; None known, none told.
        (should-not (plist-member (drover-remote-encode-record '(opencode . "ses_2") other) :task))
        (setq decoded (drover-remote-test--roundtrip record)))
      (should (equal (drover-session-task-id decoded) "H-1"))
      (should (equal (drover-task-id-of decoded) "H-1"))
      (cl-flet ((decode (task) (drover-session-task-id
                                (drover-remote-decode-record (list :k ["opencode" "s"] :task task)
                                                             "core" 'remote:core 0))))
        (should (equal (decode "0B1E5E9C-0000-4000-8000-000000000042") "0B1E5E9C-0000-4000-8000-000000000042"))
        ;; Cut short, it would name another heading: none.
        (should-not (decode (make-string 5000 ?x)))
        (should-not (decode "a\nb"))
        (should-not (decode ""))
        (should-not (decode 42))
        (should-not (decode [1 2]))))))

(ert-deftest drover-remote-test-task-of-sessions ()
  "The task a host's session serves reaches its peers, again once it changes though the record does not."
  (drover-remote-test-with nil
    (drover-test-with-state
      (require 'drover-task)
      (drover-remote-test-connect (drover-remote-test-start-agent dir))
      (drover-remote-test-command "sessions" :n 2)
      (drover-remote-test-synced 2)
      (should-not (drover-session-task-id (drover-remote-test-session "s1")))
      ;; Found serving a task there: its record is sent again.
      (drover-remote-test-command "task-session" :id "s1" :heading "H-REMOTE")
      (drover-remote-test-wait (lambda () (drover-session-task-id (drover-remote-test-session "s1"))))
      (should (equal (drover-session-task-id (drover-remote-test-session "s1")) "H-REMOTE"))
      (should (equal (drover-task-id-of (drover-remote-test-session "s1")) "H-REMOTE"))
      (should-not (drover-task-id-of (drover-remote-test-session "s0"))))))

(ert-deftest drover-remote-test-new-like-a-session ()
  "A session started like one of another host starts there, in its directory, of its harness, asking nothing."
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (let ((work (drover-remote-test-mkdir "work"))
            (opened nil))
        (drover-remote-test-command "oc-add" :sessions (vector (vector "ses_w" "In work" (directory-file-name work))))
        (drover-remote-test-wait (lambda () (drover-remote-test-oc-session "ses_w")))
        (cl-letf (((symbol-function 'drover-remote-open-started)
                   (lambda (name result &optional _hidden) (push (cons name result) opened)))
                  ((symbol-function 'completing-read) (lambda (&rest _) (error "Asked"))))
          (drover-remote-new-session (drover-remote-test-oc-session "ses_w") t))
        (should (equal (drover-remote-test-calls "create") (list (list "create" work "opencode - - - - hidden"))))
        (should (equal (car (car opened)) "agent"))
        (should (equal (plist-get (cdr (car opened)) :key) '(opencode . "ses_new1")))
        ;; Of a harness its host does not start: none, and why.
        (let ((record (drover-copy-record (drover-remote-test-oc-session "ses_w"))))
          (setf (drover-session-engine record) 'codex)
          (should (string-match-p "starts no session of the harness"
                                  (cadr (should-error (drover-remote-new-session record t) :type 'user-error)))))))))

(ert-deftest drover-remote-test-oc-buffer-buried-quiet ()
  "The OpenCode buffer of another host's quiet session is buried with this host's, its proxy telling it at once."
  (require 'drover-keys)
  (drover-remote-test-with nil
    (drover-remote-test-with-oc
      (drover-remote-test-start-oc dir "act")
      (save-window-excursion
        (delete-other-windows)
        (let ((buffer (drover-remote-test-open-oc "ses_a")))
          (should (equal (drover-remote--session-buffers (drover-remote--peer "agent"))
                         (list (cons '(opencode . "ses_a") buffer))))
          (should (equal (drover--quiet-buffers) (list buffer)))
          (let ((inhibit-message t))
            (drover-bury-quiet-sessions))
          (should-not (eq (window-buffer (selected-window)) buffer))
          (should (buffer-live-p buffer))
          (kill-buffer buffer))))))

(ert-deftest drover-remote-test-loads-without-packages ()
  "The remote layer, and what writes on headings, load from their sources with the packages of a phone's Emacs alone.
Those are opencode.el and Spyglass.  The sources are loaded, as the
phone compiles them itself: byte code compiled here would hide a package
needed to compile them."
  (let ((dir (file-name-as-directory (make-temp-file "drover-phone" t))))
    (unwind-protect
        (let ((command (drover-test-emacs-command
                        "-L" dir "--eval"
                        (format "%S" '(progn (require 'drover-remote)
                                             (require 'drover-remote-writes)
                                             (require 'drover-task)
                                             (princ (list 'magit (locate-library "magit-section")
                                                          'list (featurep 'drover-list))))))))
          (dolist (library '("drover-remote" "opencode" "spyglass"))
            (dolist (file (directory-files (file-name-directory (locate-library library)) t "\\`[^.].*\\.el\\'"))
              (copy-file file dir t)))
          (with-temp-buffer
            (let ((status (apply #'call-process (car command) nil t nil (cdr command))))
              (should (equal (list status (buffer-substring (pos-bol) (point-max)))
                             '(0 "(magit nil list nil)"))))))
      (delete-directory dir t))))

(provide 'drover-remote-test)
;;; drover-remote-test.el ends here
