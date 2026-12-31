;;; drover-test-helpers.el --- Shared test helpers for drover  -*- lexical-binding: t; -*-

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

;; A fake backend, `fake', serves `drover-test-sessions', one by one
;; through :session as well as all at once, and records
;; every action in `drover-test-calls', its prompt operations included:
;; it starts sessions of the engines `drover-test-backend-engines'.  What
;; views ask it to fetch goes to `drover-test-prefetched', the recaps
;; they ask for to `drover-test-recap-calls'.
;; `drover-test-with-backend' isolates the registry, the change hook and
;; its timer, and the view settings.  `drover-test-register-simple'
;; registers more backends, such as a second front end showing the same
;; conversations.
;;
;; Fake engines (`drover-test-register-engine') answer from
;; `drover-test-engine-defaults', `drover-test-engine-agents' and
;; `drover-test-engine-last-used', and record their calls in
;; `drover-test-engine-calls'; `drover-test-with-engines' isolates the
;; engine and model source registries.
;;
;; `drover-test-with-homes' points every engine's local state at a
;; fresh directory, so tests never read the user's;
;; `drover-test-with-state' does drover's own.

;;; Code:

(require 'ert)
(require 'url-parse)
(require 'drover)
(require 'drover-model)
(require 'drover-claude-code)
(require 'drover-codex)
(require 'drover-claude-code-transcripts)
(require 'drover-codex-rollouts)
(require 'drover-command)

;; Lists show no usage in tests but those of `drover-usage', which read
;; it from homes of their own.
(defvar drover-list-usage-function)
(setq-default drover-list-usage-function nil)

;; Nor read what sessions changed, but in the tests of `drover-changes'.
(setq drover-changes-prefetch-function nil)

;; A directory looked at slowly, the processors busy with other tests, is
;; not read in the background for it, but in the tests of that.
(setq drover--git-slow 3600)

(defun drover-test-temporary-file (prefix &optional directory)
  "Return a new temporary file named from PREFIX, a directory if DIRECTORY.
It is deleted as this Emacs exits, as it does once its tests ran,
whether they passed or not; failing to delete it is told, and lets
Emacs exit."
  (let ((file (make-temp-file prefix directory)))
    (add-hook 'kill-emacs-hook
              (lambda ()
                (with-demoted-errors "Could not delete a test's temporary file: %s"
                  (if directory (delete-directory file t) (delete-file file)))))
    file))

;; No test may touch the user's state.  Models are not remembered unless
;; a test asks for it, so that tests of sources see their answers alone,
;; and the state directory is a temporary one.
(setopt drover-remember-models nil
        drover-state-directory (drover-test-temporary-file "drover-test-state" t))

;; Nor take the name of the machine running them for this host's:
;; fixtures name other hosts, such as "core", and on a machine of that
;; name the other host was this one.
(setopt drover-host "drover-test-host")

;; Nor list what the engines recorded as drover starts, nor load a
;; front end to resume a conversation, but in the tests binding them.
(setq drover-transcript-engines nil
      drover--front-end-backends nil)

;; Nor run the user's OpenCode CLI, which opencode.el asks its version:
;; it unpacks its runtime in the temporary directory.
(setopt opencode-command "drover-test-no-opencode")

;; Nor reach the user's OpenCode service, which its registration names:
;; a request no test stubs finds no service there, and starts none.
(setopt opencode-service-registration-file
        (expand-file-name "service.json" (drover-test-temporary-file "drover-test-opencode" t)))

;; Nor let an Emacs a test starts find it, such as an agent of the
;; remote layer's tests: opencode.el looks for it under XDG_STATE_HOME.
(setenv "XDG_STATE_HOME" (drover-test-temporary-file "drover-test-xdg-state" t))

;; Nor send a request to a service no test started, wherever it learnt
;; of one.  The services of tests register in files under the temporary
;; directory: a request going elsewhere is refused, and noted with the
;; test that sent it, which fails the run once its tests ran (see
;; `batch-tests-check-functions').  The user's service received such
;; requests, from a test no stub covered.

(defconst drover-test--temporary-directory (file-truename temporary-file-directory)
  "The temporary directory, under which the services of tests register.")

(defvar drover-test-services nil
  "The URLs of the services of tests, as opencode.el read their registrations.")

(defvar drover-test-strays nil
  "What tests did with services no test started, newest first.
Each is a string telling what, in which test, and its backtrace.")

(defconst drover-test-stray-backtrace-lines 40
  "Lines of a backtrace telling where a stray request went from.")

(defun drover-test--where (base)
  "Return the running test's name and the backtrace above BASE, a function.
The backtrace's first `drover-test-stray-backtrace-lines' lines."
  (require 'backtrace)
  (format "%s:\n%s"
          (if-let* ((test (ert-running-test))) (ert-test-name test) "no test")
          (string-join (seq-take (split-string (backtrace-to-string (backtrace-get-frames base)) "\n")
                                 drover-test-stray-backtrace-lines)
                       "\n")))

(defun drover-test--stray (what)
  "Note that a test WHAT, of a service no test started."
  (push (format "%s, in %s" what (drover-test--where #'drover-test--stray)) drover-test-strays))

(defun drover-test--registration (read)
  "Call READ, reading a test's registration file, and note the URL it names.
Read nothing, and return nil, for a file outside the temporary directory:
it tells a service no test started.  An advice of
`opencode-service-read-registration'."
  (let ((file (opencode-service-registration-file)))
    ;; `file-in-directory-p' reads the directory's attributes twice, which
    ;; differ when another program writes there in between.
    (if (not (string-prefix-p drover-test--temporary-directory (file-truename file)))
        (progn (drover-test--stray (format "read the service registration %s" file))
               nil)
      (let ((registration (funcall read)))
        (when-let* ((url (plist-get registration :url)))
          (cl-pushnew url drover-test-services :test #'equal))
        registration))))

(defun drover-test--service-p (url)
  "Return non-nil when URL is of a service of the tests.
That of a peer, through its relay, or one a registration of the tests
names, the same scheme, host and port."
  (let ((parsed (url-generic-parse-url url)))
    (or (equal (url-type parsed) "relay")
        (seq-some (lambda (service)
                    (let ((known (url-generic-parse-url service)))
                      (and (equal (url-type known) (url-type parsed))
                           (equal (url-host known) (url-host parsed))
                           (eql (url-port known) (url-port parsed)))))
                  drover-test-services))))

(defun drover-test--request (method url &rest _)
  "Refuse METHOD of URL when URL is not of a service of the tests.
An advice of `opencode-transport-request'."
  (unless (drover-test--service-p url)
    (drover-test--stray (format "sent %s %s" (upcase (symbol-name method)) url))
    (error "A test sent %s %s to a service no test started" method url)))

(defun drover-test--strays-check ()
  "Return what tests did with services no test started, or nil.
One of `batch-tests-check-functions'."
  (when drover-test-strays
    (format "Tests reached services no test started, %d time%s:\n\n%s"
            (length drover-test-strays) (if (cdr drover-test-strays) "s" "")
            (string-join (reverse drover-test-strays) "\n\n"))))

(with-eval-after-load 'opencode-service
  (advice-add 'opencode-service-read-registration :around #'drover-test--registration))
(with-eval-after-load 'opencode-transport
  (advice-add 'opencode-transport-request :before #'drover-test--request))
(defvar batch-tests-check-functions)
(add-hook 'batch-tests-check-functions #'drover-test--strays-check)

(defun drover-test-emacs-command (&rest arguments)
  "Return the command of a batch Emacs given ARGUMENTS, as a test starts one.
It runs this Emacs's own program, with -Q and --batch, the cache of
native code this Emacs uses, never the user's, and native code or byte
code as this Emacs does: drover's files load from where the user's
Emacs may load them, and Emacs would run what that Emacs compiled of
them (see ELN_CACHE and NATIVE in the Makefile)."
  (append (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch")
          (and (featurep 'native-compile)
               (list "--eval" (format "%S" `(progn (startup-redirect-eln-cache ,(car native-comp-eln-load-path))
                                                   (setq load-no-native ,load-no-native)))))
          arguments))

;; Nor copy a record of drover's with `copy-sequence', whose copy Emacs's
;; native compiler may set a slot of wrongly (see `drover-copy-record').
;; A copy so made is noted with its test, which fails the run once its
;; tests ran, compiled to native code or not.

(defvar drover-test-record-copies nil
  "Records of drover's `copy-sequence' copied, newest first.
Each is a string telling the record's type, the test and the backtrace,
one for each function and test, `drover-test-record-copies-kept' at most.")

(defconst drover-test-record-copies-kept 20
  "Copies of records `drover-test-record-copies' tells at most.")

(defvar drover-test--record-copy-count 0
  "Records of drover's `copy-sequence' copied, each counted.")

(defvar drover-test--record-copy-places (make-hash-table :test #'equal)
  "The functions and tests that copied records of drover's, as keys.")

(defun drover-test--record-copy (sequence)
  "Note when SEQUENCE, a record of drover's, is copied but by `drover-copy-record'.
Records of `cl-defstruct' alone: EIEIO's objects, which transient
copies, are not drover's to copy.  The function copying it is the first named past `copy-sequence'
in the backtrace, its advice and `apply' being nearer.  An advice of
`copy-sequence'."
  (when (and (recordp sequence)
             (symbolp (aref sequence 0))
             (string-prefix-p "drover" (symbol-name (aref sequence 0)))
             (cl-typep (cl-find-class (aref sequence 0)) 'cl-structure-class))
    (let ((past nil)
          (caller nil))
      (mapbacktrace (lambda (_evaluated function _arguments _flags)
                      (cond ((eq function 'copy-sequence) (setq past t))
                            ((and past (not caller) (symbolp function)) (setq caller function))))
                    #'drover-test--record-copy)
      (unless (eq caller 'drover-copy-record)
        (cl-incf drover-test--record-copy-count)
        (let ((place (list caller (and (ert-running-test) (ert-test-name (ert-running-test))))))
          (when (and (not (gethash place drover-test--record-copy-places))
                     (length< drover-test-record-copies drover-test-record-copies-kept))
            (puthash place t drover-test--record-copy-places)
            (push (format "copy-sequence copied a %s, in %s" (aref sequence 0)
                          (drover-test--where #'drover-test--record-copy))
                  drover-test-record-copies)))))))

(defun drover-test--record-copies-check ()
  "Return the copies of drover's records `copy-sequence' made, or nil.
One of `batch-tests-check-functions'."
  (when (> drover-test--record-copy-count 0)
    (format "Records of drover's were copied with copy-sequence, not drover-copy-record, %d time%s; in %d place%s:\n\n%s"
            drover-test--record-copy-count (if (= drover-test--record-copy-count 1) "" "s")
            (length drover-test-record-copies) (if (cdr drover-test-record-copies) "s" "")
            (string-join (reverse drover-test-record-copies) "\n\n"))))

(advice-add 'copy-sequence :before #'drover-test--record-copy)
(add-hook 'batch-tests-check-functions #'drover-test--record-copies-check)

;; Nor ask a model how a repository works, but in the tests stubbing one.
(defvar drover-repo-generate-function)
(defvar drover-stall--unwatched)
(defvar drover-wrap-up--closing)
(setq drover-repo-generate-function (lambda (_prompt _system callback)
                                      (funcall callback (list :failure "no model in tests"))))

;; Nor the conversations the engines recorded: their homes are empty
;; directories, but in the tests binding others.  OpenCode's database
;; too, which XDG_DATA_HOME may otherwise place.
(defvar drover-opencode-database)
(let ((home (drover-test-temporary-file "drover-test-home" t)))
  (setopt drover-claude-code-home (expand-file-name "claude" home)
          drover-codex-home (expand-file-name "codex" home)
          drover-opencode-database (expand-file-name "opencode/opencode.db" home)
          drover-claude-code-agents-interval nil))

;;;; The fake backend

(defvar drover-test-sessions nil
  "Sessions the fake backend serves.")

(defvar drover-test-calls nil
  "Actions the fake backend received, newest first, as (OPERATION ID . ARGUMENTS).
Its :create is recorded as (:create DIRECTORY ENGINE OPTIONS).")

(defvar drover-test-backend-engines '(fake)
  "Engines whose sessions the fake backend starts, its :engines.")

(defvar drover-test-create-error nil
  "Message the fake backend's :create fails with, or nil to succeed.")

(defvar drover-test-check-result 'fake-token
  "What the fake backend's :check returns: `cancel', `discard', or a token for :send.
The token `waiting-token' is one whose prompt waits on a request (see
:waits).")

(defvar drover-test-options nil
  "What the fake sessions run, as an alist (ID . PLIST), for :options.")

(defvar drover-test-prefetched nil
  "Sessions the fake backend was asked to complete, by :prefetch, newest call first.
Each entry lists the identifiers of one call, in order.")

(defvar drover-test-recaps nil
  "Recaps of the fake sessions, as an alist (ID . RECAP), for :recap.
A session missing here recaps a prompt \"Prompt of ID\" and a reply
\"Reply of ID\".")

(defvar drover-test-recap-calls nil
  "Sessions whose recap the fake backend was asked for, newest first.")

(defvar drover-test-recap-later nil
  "Non-nil when the fake backend's :recap answers later.
Its callbacks then go to `drover-test-recap-pending', newest first, as
\(ID . CALLBACK).")

(defvar drover-test-recap-pending nil
  "Callbacks of :recap not answered yet, as (ID . CALLBACK), newest first.")

(defun drover-test--recap (session callback)
  "Call CALLBACK with the recap of SESSION, as :recap does, now or later."
  (let ((id (drover-session-id session)))
    (push id drover-test-recap-calls)
    (if drover-test-recap-later
        (push (cons id callback) drover-test-recap-pending)
      (funcall callback (if-let* ((entry (assoc id drover-test-recaps)))
                            (cdr entry)
                          (list :prompt (concat "Prompt of " id) :reply (concat "Reply of " id)))))))

(defvar drover-test-settable nil
  "What the fake sessions can change, as an alist (ID . KEYWORDS).
It answers :settable; a session missing here can change all three.")

(defconst drover-test-now 1800000000.0
  "A fixed current time for tests.")

(defun drover-test-session (id &rest properties)
  "Return a fake session ID with PROPERTIES, keyword arguments of `drover-session-create'.
The title defaults to \"Session ID\"."
  (apply #'drover-session-create
         (append properties (list :backend 'fake :id id :title (concat "Session " id)))))

(defun drover-test-tree-shape (nodes)
  "Return trees NODES as nested lists of session identifiers."
  (mapcar (lambda (node)
            (cons (drover-session-id (drover-node-session node))
                  (drover-test-tree-shape (drover-node-children node))))
          nodes))

(defun drover-test--recorder (operation)
  "Return a fake backend function recording OPERATION."
  (lambda (session &rest arguments)
    (push (append (list operation (drover-session-id session)) arguments) drover-test-calls)))

(defun drover-test--create (directory engine options then else)
  "Start a fake session of ENGINE in DIRECTORY with OPTIONS, as :create does.
The session is served from then on, and given to THEN; with
`drover-test-create-error', ELSE gets that message instead."
  (push (list :create directory engine options) drover-test-calls)
  (if drover-test-create-error
      (funcall else drover-test-create-error)
    (let ((session (drover-test-session (format "new-%d" (length drover-test-sessions))
                                        :directory directory :engine engine
                                        :title (plist-get options :title))))
      (setq drover-test-sessions (append drover-test-sessions (list session)))
      (drover-backend-changed 'fake (drover-session-id session))
      (funcall then session))))

(defun drover-test--check (session text options)
  "Record the checks of TEXT and OPTIONS for SESSION, as :check does."
  (push (list :check (drover-session-id session) text options) drover-test-calls)
  drover-test-check-result)

(defun drover-test--apply-options (session options then &optional _else)
  "Record OPTIONS applied to SESSION, then call THEN, as :apply-options does."
  (push (list :apply-options (drover-session-id session) options) drover-test-calls)
  (funcall then))

(defun drover-test-register ()
  "Register the fake backend."
  (drover-register-backend
   'fake
   :label "Fake"
   :sessions (lambda () drover-test-sessions)
   :session (lambda (id)
              (seq-find (lambda (session) (equal (drover-session-id session) id))
                        drover-test-sessions))
   :start (lambda () (push '(:start nil) drover-test-calls))
   :open (drover-test--recorder :open)
   :respond (drover-test--recorder :respond)
   :interrupt (drover-test--recorder :interrupt)
   :archive (drover-test--recorder :archive)
   :mark-seen (drover-test--recorder :mark-seen)
   :rename (drover-test--recorder :rename)
   :delete (drover-test--recorder :delete)
   :fork (drover-test--recorder :fork)
   :compact (drover-test--recorder :compact)
   :new (lambda (directory) (push (list :new directory) drover-test-calls))
   :preview (lambda (session callback)
              (push (list :preview (drover-session-id session)) drover-test-calls)
              (funcall callback (concat "Preview of " (drover-session-id session))))
   :engines (lambda () drover-test-backend-engines)
   :create #'drover-test--create
   :check #'drover-test--check
   :waits (lambda (_session token) (eq token 'waiting-token))
   :apply-options #'drover-test--apply-options
   :send (drover-test--recorder :send)
   :options (lambda (session) (alist-get (drover-session-id session) drover-test-options
                                         nil nil #'equal))
   :recap #'drover-test--recap
   :prefetch (lambda (sessions)
               (push (mapcar #'drover-session-id sessions) drover-test-prefetched))
   :settable (lambda (session)
               (if-let* ((entry (assoc (drover-session-id session) drover-test-settable)))
                   (cdr entry)
                 '(:agent :model :variant)))))

(defun drover-test-register-simple (name sessions &rest properties)
  "Register backend NAME serving SESSIONS, a list or a function returning one.
PROPERTIES are more properties of `drover-register-backend', such as
:buffer.  The label is NAME, capitalized."
  (apply #'drover-register-backend name
         :label (capitalize (symbol-name name))
         :sessions (if (functionp sessions) sessions (lambda () sessions))
         properties))

(defun drover-test-serve (sessions)
  "Have the fake backend serve SESSIONS, and report that its sessions changed.
A backend reports what changes, and `drover-sessions' lists the
sessions as reported."
  (setq drover-test-sessions sessions)
  (drover-backend-changed 'fake))

(defmacro drover-test-with-core (&rest body)
  "Run BODY with drover's core state fresh, no backend registered.
What drover notes of sessions as it runs starts empty: the index, the
activity it sorts by, the sessions seen, interrupted, aged or crashed,
the fetches, the archive and the notices, and the change and bulk jobs,
whose timers are cancelled afterwards.  Every test of the core runs in
it, through `drover-test-with-backend' or a backend's own macro, so that
none sees what another left.  Options stay as they are."
  (declare (indent 0) (debug t))
  `(let ((drover--backends nil)
         (drover--started nil)
         (drover--running nil)
         (drover--change-timer nil)
         (drover--changed-keys nil)
         (drover--changed-backends nil)
         (drover--notice-carriers (make-hash-table :test #'eq :weakness 'key))
         (drover--changed-all nil)
         (drover--changed-applied nil)
         (drover--index nil)
         (drover--activity-times (make-hash-table :test #'equal))
         (drover--seen-asked (make-hash-table :test #'equal))
         (drover--interrupted (make-hash-table :test #'equal))
         (drover--aged (make-hash-table :test #'eq))
         (drover--crashes (make-hash-table :test #'equal))
         (drover-changed-hook nil)
         (drover-start-hook nil)
         (drover--closing nil)
         (drover--closing-saved nil)
         (drover--closing-deferred nil)
         (drover--closing-restored t)
         (drover--closing-written 'unread)
         (drover--history nil)
         (drover--archived nil)
         (drover--fetched-serial 0)
         (drover--fetch-generations nil)
         (drover--fetch-kept nil)
         (drover--fetch-started nil)
         (drover--fetch-pending nil)
         (drover--fetched-layout (drover-layout 'drover-session))
         (drover--archive nil)
         (drover--archive-stamp 'unread)
         (drover--archive-unwritten nil)
         (drover--archive-deferring nil)
         (drover--bulk-jobs nil)
         (drover--bulk-timer nil)
         (drover--bulk-due nil)
         (drover--notify-on (make-hash-table :test #'equal))
         (drover--notices nil))
     (unwind-protect
         (progn ,@body)
       (when (timerp drover--change-timer)
         (cancel-timer drover--change-timer))
       (when (timerp drover--bulk-timer)
         (cancel-timer drover--bulk-timer)))))

(defmacro drover-test-with-backend (sessions &rest body)
  "Run BODY with the fake backend alone registered, serving SESSIONS.
Drover's core state is fresh (`drover-test-with-core')."
  (declare (indent 1) (debug t))
  `(drover-test-with-core
     (let ((drover-history-days nil)
           (drover-sort-activity-tolerance 60)
           (drover-show-subagents 'active)
           (drover-filter nil)
           ;; Not the defaults: most tests read the groups of statuses and
           ;; the order of urgency, and say so here once.
           (drover-group-by 'status)
           (drover-sort-by 'urgency)
           (drover-sort-descending nil)
           (drover-show-history nil)
           (drover-show-archived nil)
           (drover-test-sessions ,sessions)
           (drover-test-calls nil)
           (drover-test-backend-engines '(fake))
           (drover-test-create-error nil)
           (drover-test-check-result 'fake-token)
           (drover-test-options nil)
           (drover-test-prefetched nil)
           (drover-test-recaps nil)
           (drover-test-recap-calls nil)
           (drover-test-recap-later nil)
           (drover-test-recap-pending nil)
           (drover-test-settable nil))
       (drover-test-register)
       ,@body)))

;;;; Drover's state

(defmacro drover-test-with-state (&rest body)
  "Run BODY with `drover-state-directory' a fresh directory, deleted afterwards.
What drover archived itself is read from there anew, and its warnings
are given again; no notice is pending."
  (declare (indent 0) (debug t))
  `(let ((drover-state-directory (file-name-as-directory (make-temp-file "drover-state" t)))
         (drover--archive nil)
         (drover--archive-stamp 'unread)
         (drover--archive-unwritten nil)
         (drover--archive-warned nil)
         (drover--notify-on nil)
         (drover--background-work-on nil)
         (drover-stall--unwatched nil)
         (drover-wrap-up--closing (make-hash-table :test #'equal))
         (drover--asked-choices (make-hash-table :test #'equal))
         (drover--auto-bury-off nil)
         (drover--notices nil)
         (drover--choices-warned nil))
     (unwind-protect
         (progn ,@body)
       (delete-directory drover-state-directory t))))

;;;; Fake engines

(defvar drover-test-engine-calls nil
  "Calls the fake engines received, newest first.
Each is (OPERATION ENGINE . ARGUMENTS).")

(defvar drover-test-engine-defaults nil
  "Defaults data of the fake engines, as an alist (ENGINE . DEFAULTS).
An engine missing here does not call back.")

(defvar drover-test-engine-agents nil
  "Agents of the fake engines, as an alist (ENGINE . NAMES).")

(defvar drover-test-engine-last-used nil
  "When the fake engines last took a prompt, as an alist (ENGINE . TIME).")

(defun drover-test-register-engine (name &rest properties)
  "Register NAME as a fake engine, with PROPERTIES over the fake ones.
Its label is NAME, capitalized.  Its :defaults records (:defaults NAME
DIRECTORY) and calls back at once with NAME's entry of
`drover-test-engine-defaults', if any; its :agents records (:agents
NAME DIRECTORY) and returns NAME's entry of
`drover-test-engine-agents'; its :last-used returns NAME's entry of
`drover-test-engine-last-used'.  It has no :resolve unless PROPERTIES
give one, so it runs the choices as they are."
  (let ((fake (list :label (capitalize (symbol-name name))
                    :defaults (lambda (directory callback)
                                (push (list :defaults name directory) drover-test-engine-calls)
                                (when-let* ((entry (assq name drover-test-engine-defaults)))
                                  (funcall callback (cdr entry))))
                    :agents (lambda (directory)
                              (push (list :agents name directory) drover-test-engine-calls)
                              (alist-get name drover-test-engine-agents))
                    :last-used (lambda () (alist-get name drover-test-engine-last-used)))))
    (while properties
      (setq fake (plist-put fake (pop properties) (pop properties))))
    (apply #'drover-register-engine name fake)))

(defmacro drover-test-with-engines (&rest body)
  "Run BODY with no engine nor model source registered but those BODY registers.
No model is remembered, nor read from the file of remembered models
until BODY reads it."
  (declare (indent 0) (debug t))
  `(let ((drover--engines nil)
         (drover--model-sources nil)
         (drover--model-memory nil)
         (drover--model-memory-stamp 'unread)
         (drover--model-memory-warned nil)
         (drover--models-coming (make-hash-table :test #'equal))
         (drover--json-cache (make-hash-table :test #'equal))
         (drover-test-engine-calls nil)
         (drover-test-engine-defaults nil)
         (drover-test-engine-agents nil)
         (drover-test-engine-last-used nil))
     ,@body))

(defun drover-test-model (id &rest properties)
  "Return a `drover-model' ID with PROPERTIES.
PROPERTIES are keyword arguments of `drover-model-create'; the engines
default to (fake)."
  (apply #'drover-model-create (append properties (list :id id :engines '(fake)))))

;;;; Engine homes

(defconst drover-test-claude-catalog
  "{\"version\": 2, \"fetchedAt\": 1793029978843, \"staleAt\": 1793033473038,
    \"catalog\": {\"surface\": \"cc\",
     \"config\": {\"id\": \"cc\", \"models\": [
       {\"id\": \"claude-opus-5-5\", \"name\": \"Opus 5.5\", \"short_name\": \"Opus\", \"section\": \"main\",
        \"thinking\": {\"type\": \"effort\", \"effort_options\": [
          {\"id\": \"low\", \"name\": \"Low\"},
          {\"id\": \"medium\", \"name\": \"Medium\", \"badge\": {\"message\": \"Recommended\", \"variant\": \"neutral\"}},
          {\"id\": \"high\", \"name\": \"High\"}, {\"id\": \"xhigh\", \"name\": \"Extra\"}]},
        \"runtime\": {\"max_input_tokens\": 1000000, \"effort_levels\": [\"low\", \"medium\", \"high\", \"xhigh\", \"max\"],
                    \"default_effort\": \"medium\", \"family\": \"opus\"}},
       {\"id\": \"claude-opus-5\", \"name\": \"Opus 5\", \"short_name\": \"Opus\", \"section\": \"main\",
        \"thinking\": {\"type\": \"effort\", \"effort_options\": [
          {\"id\": \"low\", \"name\": \"Low\"}, {\"id\": \"medium\", \"name\": \"Medium\"},
          {\"id\": \"high\", \"name\": \"High\", \"badge\": {\"message\": \"Recommended\", \"variant\": \"neutral\"}},
          {\"id\": \"xhigh\", \"name\": \"Extra\"}]},
        \"runtime\": {\"effort_levels\": [\"low\", \"medium\", \"high\", \"xhigh\"], \"default_effort\": \"high\",
                    \"family\": \"opus\"}},
       {\"id\": \"claude-sonnet-5-5\", \"name\": \"Sonnet 5.5\", \"short_name\": \"Sonnet\", \"section\": \"main\",
        \"badge\": {\"message\": \"Org default\", \"variant\": \"neutral\"},
        \"thinking\": {\"type\": \"effort\", \"effort_options\": [
          {\"id\": \"low\", \"name\": \"Low\"},
          {\"id\": \"medium\", \"name\": \"Medium\", \"admin_default\": true,
           \"badge\": {\"message\": \"Default\", \"variant\": \"neutral\"}},
          {\"id\": \"high\", \"name\": \"High\"}]},
        \"runtime\": {\"effort_levels\": [\"low\", \"medium\", \"high\"], \"default_effort\": \"medium\",
                    \"family\": \"sonnet\"}},
       {\"id\": \"claude-haiku-4-5-20251001\", \"name\": \"Haiku 4.5\", \"short_name\": \"Haiku\", \"section\": \"main\",
        \"auto_permission_mode\": \"unavailable\"}],
      \"provider_alias_targets\": {
        \"haiku\": {\"default\": \"claude-haiku-4-5-20251001\"},
        \"opus\": {\"default\": \"claude-opus-5-5\",
                 \"per_provider\": {\"bedrock\": \"claude-opus-5\", \"vertex\": \"claude-opus-5-5\"}},
        \"sonnet\": {\"default\": \"claude-sonnet-5-5\"}},
      \"settings_vocabulary\": {\"effort_level\": {\"high\": 3, \"low\": 1, \"max\": 5, \"medium\": 2, \"xhigh\": 4}}},
     \"state\": {\"id\": \"cc\", \"model\": \"claude-sonnet-5-5\", \"selection_source\": \"org_configuration\",
               \"thinking\": {\"type\": \"effort\", \"effort\": \"medium\"},
               \"thinking_by_model\": [
                 {\"id\": \"claude-opus-5-5\", \"thinking\": {\"type\": \"effort\", \"effort\": \"medium\"}},
                 {\"id\": \"claude-opus-5\", \"thinking\": {\"type\": \"effort\", \"effort\": \"high\"}}]}}}"
  "A model catalog as Claude Code 2.1.316 caches it, trimmed.
Its models tell their effort levels twice: those of the picker,
`thinking.effort_options', and those the CLI runs them at,
`runtime.effort_levels', which hold max for Opus 5.5 where the picker
does not.  `provider_alias_targets' maps aliases to identifiers, Bedrock
to its own Opus; the state serves Sonnet 5.5 as the default.")

(defun drover-test-write-claude-catalog (&optional content)
  "Write CONTENT, by default `drover-test-claude-catalog', as Claude Code's catalog."
  (drover-test-write (expand-file-name "cache/model-catalog/org-cc.json" drover-claude-code-home)
                     (or content drover-test-claude-catalog)))

(defconst drover-test-claude-acp-models
  '(("default" . "Default (recommended)") ("opus" . "Opus 5.5")
    ("opus[1m]" . "Opus 5.5 (1M context)") ("sonnet" . "Sonnet 5.5") ("haiku" . "Haiku 4.5"))
  "The models Claude Code's ACP agent lists, as (VALUE . NAME).
The values of its model option, as claude-agent-acp 0.81 builds it from
the models the SDK supports: aliases, \"default\" first, names given
their version.")

(defconst drover-test-codex-models-cache
  "{\"fetched_at\": \"2026-09-18T21:02:56.909415Z\", \"client_version\": \"0.155.0\",
    \"models\": [
     {\"slug\": \"gpt-5.5\", \"display_name\": \"GPT-5.5\", \"visibility\": \"list\",
      \"default_reasoning_level\": \"xhigh\",
      \"supported_reasoning_levels\": [{\"effort\": \"low\", \"description\": \"Fast\"},
                                     {\"effort\": \"medium\"}, {\"effort\": \"high\"},
                                     {\"effort\": \"xhigh\"}]},
     {\"slug\": \"gpt-6-astra\", \"display_name\": \"GPT-6-Astra\", \"visibility\": \"list\",
      \"default_reasoning_level\": \"low\",
      \"supported_reasoning_levels\": [{\"effort\": \"low\"}, {\"effort\": \"medium\"},
                                     {\"effort\": \"high\"}, {\"effort\": \"xhigh\"},
                                     {\"effort\": \"max\"}, {\"effort\": \"ultra\"}]}]}"
  "Codex's models cache, models_cache.json, as Codex 0.155 writes it, trimmed.")

(defun drover-test-write (file content)
  "Write CONTENT to FILE, creating its directory.
Its lines end in a line feed alone on every system, as the programs
writing the files drover reads end them."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert content))))

(defun drover-test-program (file script)
  "Write a program running SCRIPT, a POSIX shell script, as FILE; return its name.
That is FILE, executable.  Windows starts no script, so there it is a
batch file beside it, FILE.cmd, having the shell of MSYS2 or Git for
Windows run FILE, as npm's shims start its programs there; the test is
skipped without such a shell."
  (drover-test-write file (concat "#!/bin/sh\n" script))
  (set-file-modes file #o755)
  (if (not (memq system-type '(windows-nt ms-dos)))
      file
    (let ((shell (or (executable-find "sh") (ert-skip "No POSIX shell to run a script"))))
      (drover-test-write (concat file ".cmd")
                         (format "@\"%s\" \"%s\" %%*\r\n"
                                 (subst-char-in-string ?/ ?\\ (expand-file-name shell))
                                 (expand-file-name file)))
      (concat file ".cmd"))))

(defun drover-test-wait-commands (&optional seconds)
  "Wait for the commands of `drover-command-run' to end, SECONDS at most.
SECONDS defaults to 10.  Return non-nil when they all ended."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (> (hash-table-count drover-command--jobs) 0)
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (zerop (hash-table-count drover-command--jobs))))

(defun drover-test-wait-unless-busy (predicate seconds busy)
  "Run timers and processes until PREDICATE returns non-nil; return its value.
SECONDS at most, leaving out the time BUSY, a function, returns non-nil:
the time programs Emacs started run, which a busy machine stretches as
it pleases.  On Windows, with every processor busy, Git and a shell take
seconds each to start, and ripgrep longer to read fresh files.  Two
minutes at most in all, so that what never ends still fails."
  (let ((left seconds)
        (last (float-time))
        (deadline (+ (float-time) 120))
        value)
    (while (and (not (setq value (funcall predicate))) (> left 0) (< last deadline))
      (accept-process-output nil 0.01)
      (let ((now (float-time)))
        (unless (funcall busy)
          (setq left (- left (- now last))))
        (setq last now)))
    value))

(defun drover-test-wait-actions (&optional seconds)
  "Wait for the actions on several sessions to end, SECONDS at most.
SECONDS defaults to 10.  Return non-nil when they all ended."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and drover--bulk-jobs (< (float-time) deadline))
      (accept-process-output nil 0.005))
    (null drover--bulk-jobs)))

(defvar drover-test--processor-tick nil
  "The step of this Emacs's processor time, once found.")

(defun drover-test-processor-tick ()
  "Return the seconds by which this Emacs's processor time moves.
Windows counts the processor time of a process at its clock's
interrupts, 15.625 ms apart; macOS and GNU/Linux count microseconds.
Found once, as the smallest of a few steps of `get-internal-run-time'."
  (or drover-test--processor-tick
      (let ((last (float-time (get-internal-run-time)))
            (deadline (+ (float-time) 2))
            (steps 0)
            (tick nil))
        (while (and (< steps 3) (< (float-time) deadline))
          (let ((now (float-time (get-internal-run-time))))
            (when (> now last)
              (setq tick (min (- now last) (or tick (- now last)))
                    steps (1+ steps)
                    last now))))
        (setq drover-test--processor-tick
              (or tick (error "The processor time of this Emacs does not move"))))))

(defun drover-test-least-run (seconds processor)
  "Return the least time Emacs can have run of SECONDS that passed.
PROCESSOR is the processor time it used meanwhile.  With every
processor busy, the system keeps Emacs waiting as long as it pleases,
which only adds to the time that passed; the processor time counts
Emacs's own work, less a step of its clock (see
`drover-test-processor-tick'), and its other threads' too: no more of
it than passed.  A bound on this fails for work that surely took
longer, however busy the machine."
  (max 0.0 (min seconds (- processor (drover-test-processor-tick)))))

(defun drover-test-run-time (function)
  "Call FUNCTION; return the least time this Emacs can have run meanwhile, and its value.
The value is (SECONDS . VALUE), SECONDS as `drover-test-least-run'
counts them."
  (drover-test-processor-tick)
  (let* ((start (float-time))
         (processor (float-time (get-internal-run-time)))
         (value (funcall function)))
    (cons (drover-test-least-run (- (float-time) start)
                                 (- (float-time (get-internal-run-time)) processor))
          value)))

(defun drover-test-lag (function &optional run)
  "Call FUNCTION, and return the longest Emacs went meanwhile without running timers.
In seconds: a timer ticks every hundredth of a second, so that a call
making Emacs wait, a process starting or a command running, shows.
With RUN non-nil, the least time Emacs can have run in that stretch
rather than the time that passed (see `drover-test-least-run'): what
the machine being busy makes it wait does not count."
  (when run
    (drover-test-processor-tick))
  (let* ((last (float-time))
         (processor (float-time (get-internal-run-time)))
         (lag 0)
         (gap (lambda ()
                (let* ((now (float-time))
                       (running (float-time (get-internal-run-time)))
                       (passed (if run (drover-test-least-run (- now last) (- running processor)) (- now last))))
                  (setq lag (max lag passed)
                        last now
                        processor running))))
         (timer (run-at-time 0 0.01 gap)))
    (unwind-protect
        (progn (funcall function)
               (funcall gap)
               lag)
      (cancel-timer timer))))

(defmacro drover-test-with-slow-starts (&rest body)
  "Run BODY with every process Emacs starts taking a second to start.
As on a managed Mac, where security agents hold each program's execution
while `posix_spawn' makes Emacs wait.  Advising `make-process' may
compile a trampoline for it first, which takes a while: what is timed
runs within BODY."
  (declare (indent 0) (debug t))
  `(let ((slow (lambda (start &rest arguments)
                 ;; Not `sleep-for', which runs timers meanwhile.
                 (let ((end (+ (float-time) 1)))
                   (while (< (float-time) end)))
                 (apply start arguments))))
     (advice-add 'make-process :around slow)
     (unwind-protect
         (progn ,@body)
       (advice-remove 'make-process slow))))

(defmacro drover-test-with-homes (&rest body)
  "Run BODY with the local state of every engine under a fresh directory.
The directory is bound to `home' in BODY, and deleted afterwards.
`drover-claude-code-home' is its \"claude\", the managed settings
`managed', `drover-codex-home' \"codex\", `drover-opencode-database'
\"opencode/opencode.db\", the registration of OpenCode's service
\"opencode/service.json\", which names none, and
`drover-state-directory' \"state\"; Claude Code gets no start flags, and
starts in the directory asked for.  Environment variables overriding
them are cleared, the Windows registry reads nothing, and cached JSON
is forgotten."
  (declare (indent 0) (debug t))
  `(let ((home (file-name-as-directory (make-temp-file "drover-homes" t))))
     ;; `dlet': `drover-opencode-database' may not be defined yet.
     (dlet ((drover-claude-code-home (expand-file-name "claude" home))
            (drover-claude-code-managed-directory (expand-file-name "managed" home))
            (drover-state-directory (expand-file-name "state" home))
            (drover-codex-home (expand-file-name "codex" home))
            (drover-opencode-database (expand-file-name "opencode/opencode.db" home))
            (opencode-service-registration-file (expand-file-name "opencode/service.json" home))
            (drover-claude-code-start-flags-function (lambda () ""))
            (drover-claude-code-project-directory-function nil)
            (drover--json-cache (make-hash-table :test #'equal))
            (process-environment
             (seq-remove (lambda (entry)
                           (string-match-p
                            "\\`\\(?:ANTHROPIC_\\|CLAUDE_CODE_EFFORT_LEVEL=\\|CLAUDE_CODE_USE_\\|CLAUDE_CONFIG_DIR=\\|CODEX_HOME=\\|XDG_DATA_HOME=\\)"
                            entry))
                         process-environment)))
       (unwind-protect
           (cl-letf (((symbol-function 'w32-read-registry) #'ignore))
             ,@body)
         (delete-directory home t)))))

;;;; What prints

;; Emacs prints a value whole in an error's data, in `format', in a
;; value evaluated; its printer, without `print-circle', prints a
;; structure again from every path reaching it.  A structure leading
;; back to what holds it prints with the square of what that holds.
;;
;; Counting the characters calls Lisp for each, which allocates, so
;; garbage can be collected while Emacs prints.  A collection removes
;; the entries of a weak table whose keys died, and Emacs's printer,
;; which counted the table's entries as it began it, then reads past
;; their end and crashes (Emacs 31.1).  What drover keeps holds such
;; tables, and earlier tests leave dead keys in them.

(defun drover-test-printed-length (object limit)
  "Return how many characters `prin1' writes for OBJECT, or nil past LIMIT.
It prints whole, as Emacs prints an error's data, and stops at LIMIT.
No garbage is collected meanwhile, the weak tables printing whole too."
  (let ((count 0)
        (print-length nil)
        (print-level nil)
        (print-circle nil)
        (gc-cons-threshold most-positive-fixnum))
    (catch 'drover-test-printed-length
      (prin1 object (lambda (_char)
                      (when (> (setq count (1+ count)) limit)
                        (throw 'drover-test-printed-length nil))))
      count)))

(defconst drover-test-kept-regexp "\\`\\(?:drover\\|spyglass\\|magit-root-section\\'\\)"
  "What the names of the variables holding drover's state match.")

(defun drover-test-kept ()
  "Return what drover keeps, as (NAME . OBJECT).
Those are the values of the variables `drover-test-kept-regexp' matches,
global and local to any buffer, the timers running functions other than
Emacs's own, and the filters, sentinels and properties of processes.
Garbage is collected first: a weak table then holds only what something
else keeps, not what tests run before left behind."
  (garbage-collect)
  (let ((kept nil))
    (mapatoms (lambda (symbol)
                (when (and (boundp symbol)
                           (not (keywordp symbol))
                           (symbol-value symbol)
                           (string-match-p drover-test-kept-regexp (symbol-name symbol))
                           ;; The tests' own, as what they noted.
                           (not (string-prefix-p "drover-test" (symbol-name symbol))))
                  (push (cons (symbol-name symbol) (symbol-value symbol)) kept))))
    (dolist (buffer (buffer-list))
      (pcase-dolist (`(,variable . ,value) (seq-filter #'consp (buffer-local-variables buffer)))
        (when (and value (string-match-p drover-test-kept-regexp (symbol-name variable)))
          (push (cons (format "%s in %s" variable (buffer-name buffer)) value) kept))))
    (dolist (timer (append timer-list timer-idle-list))
      (push (cons (format "a timer of %S" (let ((function (timer--function timer)))
                                            (if (symbolp function) function (type-of function))))
                  timer)
            kept))
    (dolist (process (process-list))
      (push (cons (format "process %s" (process-name process))
                  (list (process-filter process) (process-sentinel process) (process-plist process)))
            kept))
    kept))

(defun drover-test-prints-in-proportion (sessions &optional objects)
  "Check that what drover keeps prints in proportion to SESSIONS, a count.
Each value `drover-test-kept' returns prints within 10 kB a session, and
each of OBJECTS, an alist (NAME . OBJECT) of things held once a session,
such as a record or a row, within 20 kB whatever the sessions: one
leading back to what holds it would print it all."
  (let ((limit (+ 65536 (* 10000 sessions))))
    (pcase-dolist (`(,name . ,object) (drover-test-kept))
      (ert-info ((format "%s, for %d sessions" name sessions))
        (should (drover-test-printed-length object limit)))))
  (pcase-dolist (`(,name . ,object) objects)
    (ert-info ((format "%s, alone" name))
      (should object)
      (should (drover-test-printed-length object 20000)))))

(defun drover-test-forgets-sections (draw)
  "Check that DRAW, which draws the current buffer anew, lets its old sections go.
Their markers are detached: those left would slow each later insertion.
The sections drawn then have markers of their own."
  (cl-flet ((markers ()
              (let ((markers nil))
                (magit-map-sections (lambda (section)
                                      (push (oref section start) markers)
                                      (push (oref section end) markers)))
                markers)))
    (let ((before (markers)))
      (should (seq-every-p #'marker-buffer before))
      (funcall draw)
      (should-not (seq-some #'marker-buffer before))
      (should (seq-every-p (lambda (marker) (eq (marker-buffer marker) (current-buffer))) (markers))))))

(defmacro drover-test-in-remote-directory (&rest body)
  "Run BODY in a directory of another machine, which must not be asked anything."
  (declare (indent 0) (debug t))
  `(let ((default-directory "/elsewhere:/")
         (file-name-handler-alist
          (list (cons "\\`/elsewhere:"
                      (lambda (operation &rest _)
                        (error "Asked another machine for `%s'" operation))))))
     ,@body))

;;;; Org files

(defvar org-agenda-files)
(defvar org-id-files)
(defvar org-id-locations)

(defun drover-test-know-org (file)
  "Have Org know FILE, as it knows the user's: of the agenda, the IDs in it located.
The variables are the test's own, which it binds."
  (cl-pushnew file org-agenda-files :test #'equal)
  (cl-pushnew file org-id-files :test #'equal)
  (with-temp-buffer
    (insert-file-contents file)
    (while (re-search-forward "^[ \t]*:ID:[ \t]+\\(.*?\\)[ \t]*$" nil t)
      (puthash (match-string 1) file org-id-locations))))

(defmacro drover-test-with-org-file (content &rest body)
  "Run BODY in the buffer of `file', a fresh Org file of CONTENT Org knows.
The agenda and the ID locations are the test's, holding that file alone
\(see `drover-test-know-org'); it is deleted after."
  (declare (indent 1) (debug t))
  `(let* ((directory (file-name-as-directory (make-temp-file "drover-org" t)))
          (file (expand-file-name "work.org" directory))
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil)
          (org-id-track-globally t)
          (org-id-locations-file (expand-file-name "id-locations" directory))
          (org-agenda-files nil))
     (unwind-protect
         (progn
           (drover-test-write file ,content)
           (with-current-buffer (find-file-noselect file)
             (org-mode)
             (drover-test-know-org file)
             ,@body))
       (when-let* ((buffer (find-buffer-visiting file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory directory t))))

(provide 'drover-test-helpers)
;;; drover-test-helpers.el ends here
