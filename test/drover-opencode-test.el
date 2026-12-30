;;; drover-opencode-test.el --- Tests of the OpenCode backend  -*- lexical-binding: t; -*-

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

;; Every opencode.el function the backend calls is stubbed: the registry
;; serves `drover-opencode-test-entries', the status functions follow
;; the `opencode-state' contract, and actions are recorded in
;; `drover-opencode-test-calls'.  No request reaches a service.  The
;; engine's tests answer from the catalogs of `drover-opencode-fixtures';
;; those of the prompt operations go through opencode.el's own switches
;; and send checks, with `opencode-request' stubbed.

;;; Code:

(require 'drover-test-helpers)
;; opencode first: drover loads the backend once opencode is loaded.
(require 'opencode)
(require 'drover-opencode)
(require 'drover-search)
(require 'drover-prompt)
(require 'drover-opencode-fixtures)
(require 'drover-items)
(require 'drover-remote-items)
(require 'drover-drafts)

(defvar opencode-state-updated-functions)
(defvar opencode-session-buffer-functions)

(defvar drover-opencode-test-entries nil
  "Registry entries `opencode-state-sessions' returns.")

(defvar drover-opencode-test-calls nil
  "Calls of stubbed opencode.el functions, newest first, as (FUNCTION . ARGUMENTS).")

(defvar drover-opencode-test-fetches nil
  "Pending projects fetches, oldest first, as (CALLBACK . ELSE).")

(defvar drover-opencode-test-handlers nil
  "Registered event handlers, oldest first, as (TYPE . FUNCTION).")

(defvar drover-opencode-test-branches '(("/work/drover/" . "main") ("/work/opencode/" . "dev"))
  "Branches of the directories, for the stubbed `drover-git-branch'.")

(defvar drover-opencode-test-projects
  '(((id . "prj_drover") (name . "Drover") (canonical . "/work/drover"))
    ((id . "prj_opencode") (canonical . "/work/opencode") (sandboxes "/work/opencode-wt"))
    ((id . "global") (canonical . "/")))
  "Projects of the stubbed service.")

(defun drover-opencode-test--unread-p (entry)
  "Return non-nil when registry ENTRY is unread.
This follows the `opencode-state' contract."
  (let ((idle (plist-get entry :idle))
        (viewed (plist-get entry :viewed)))
    (and (not (plist-get entry :running)) idle (or (null viewed) (< viewed idle)))))

(defun drover-opencode-test--status (entry)
  "Return the status of registry ENTRY, per the `opencode-state' contract."
  (cond ((plist-get entry :requests) 'waiting)
        ((plist-get entry :running) (if (plist-get entry :retry) 'retrying 'working))
        ((drover-opencode-test--unread-p entry)
         (if (eq (plist-get entry :outcome) 'failed) 'failed 'done))
        (t 'idle)))

(defun drover-opencode-test--since (entry)
  "Return when the status of registry ENTRY began.
This follows the `opencode-state' contract."
  (pcase (drover-opencode-test--status entry)
    ('waiting (plist-get (car (plist-get entry :requests)) :time))
    ((or 'working 'retrying) (plist-get entry :started))
    ((or 'failed 'done) (plist-get entry :idle))))

(defun drover-opencode-test--recorder (function)
  "Return a stub of FUNCTION recording its calls."
  (lambda (&rest arguments)
    (push (cons function arguments) drover-opencode-test-calls)
    nil))

(defvar drover-opencode-test-hold nil
  "Non-nil to hold the answers to confirmed actions in `drover-opencode-test-held'.
The stubs of `opencode-session-interrupt', `opencode-session-view' and
`opencode-session-delete' answer at once otherwise, as the service took
them.")

(defvar drover-opencode-test-held nil
  "Confirmed actions whose answers are held, newest first.
Each is (FUNCTION ID THEN ELSE): THEN takes no argument, ELSE an
`opencode-error'.")

(defun drover-opencode-test--confirmer (function value)
  "Return a stub of FUNCTION, of an ID, THEN and ELSE, recording its calls.
THEN gets VALUE, or no argument when VALUE is `none', at once, unless
`drover-opencode-test-hold' holds the answers."
  (lambda (id &rest arguments)
    (push (list function id) drover-opencode-test-calls)
    ;; View takes IDLE first.
    (let* ((callbacks (if (eq function 'opencode-session-view) (cdr arguments) arguments))
           (then (nth 0 callbacks))
           (else (nth 1 callbacks))
           (answer (and then (lambda () (if (eq value 'none) (funcall then) (funcall then value))))))
      (if drover-opencode-test-hold
          (push (list function id answer else) drover-opencode-test-held)
        (when answer (funcall answer))))
    nil))

(defun drover-opencode-test-answer-held (&optional refusal)
  "Answer the oldest action held, refused with REFUSAL when given."
  (let ((held (car (last drover-opencode-test-held))))
    (should held)
    (setq drover-opencode-test-held (butlast drover-opencode-test-held))
    (if refusal
        (funcall (or (nth 3 held) #'ignore)
                 (opencode-error--make :status 409 :method 'post :path (concat "/api/session/" (nth 1 held))
                                       :message refusal))
      (funcall (or (nth 2 held) #'ignore)))))

(defvar drover-opencode-test-fetched nil
  "Callback of the last stubbed `opencode-session-fetch'.")

(defvar drover-opencode-test-archives nil
  "Archives asked of the stubbed `opencode-session-archive', newest first.
Each is (ID RESTORE THEN ELSE), for a test to answer as the service does.")

(defun drover-opencode-test-answer-archive (id &optional refusal)
  "Answer the oldest archive asked of session ID, with REFUSAL if given.
REFUSAL is the error's message: ELSE gets the `opencode-error' of a
409, as the service refuses; otherwise THEN gets the session's info."
  (let ((asked (car (last (seq-filter (lambda (asked) (equal (car asked) id))
                                      drover-opencode-test-archives)))))
    (should asked)
    (setq drover-opencode-test-archives (remq asked drover-opencode-test-archives))
    ;; Without callbacks, as restoring asks, opencode.el reports itself.
    (if refusal
        (funcall (or (nth 3 asked) #'ignore)
                 (opencode-error--make :status 409 :method 'patch
                                       :path (concat "/api/session/" id) :message refusal))
      (funcall (or (nth 2 asked) #'ignore) `((id . ,id))))))

(defmacro drover-opencode-test-with (entries &rest body)
  "Run BODY with the OpenCode backend alone registered, over registry ENTRIES."
  (declare (indent 1) (debug t))
  `(drover-test-with-core
     (let ((drover--confirming nil)
           (drover-opencode-test-archives nil)
           (drover-opencode-test-hold nil)
           (drover-opencode-test-held nil)
           (drover-show-subagents 'active)
           (drover-show-history nil)
           (drover-show-archived nil)
           (drover-opencode--archived-ids nil)
           (drover-opencode--refetch-timer nil)
           (drover-opencode--projects nil)
           (drover-opencode--made nil)
           (drover-opencode--hiding (make-hash-table :test #'equal))
           (drover-opencode--projects-fetching nil)
           (drover-opencode--projects-stale nil)
           (drover-opencode--projects-known nil)
           (opencode-state-updated-functions nil)
           (opencode-session-buffer-functions nil)
           (opencode-catalog-changed-functions nil)
           (opencode-handed-back-functions nil)
           (opencode-input-sent-functions nil)
           (opencode-session-buffers (make-hash-table :test #'equal))
           (drover-opencode-test-entries ,entries)
           (drover-opencode-test-calls nil)
           (drover-opencode-test-fetches nil)
           (drover-opencode-test-handlers nil))
       (cl-letf (((symbol-function 'opencode-state-sessions)
                  (lambda (&optional archived)
                    (should-not archived)
                    drover-opencode-test-entries))
                 ((symbol-function 'opencode-state-get)
                  (lambda (id)
                    (seq-find (lambda (entry) (equal (plist-get entry :id) id))
                              drover-opencode-test-entries)))
                 ((symbol-function 'opencode-state-descendants)
                  (lambda (id)
                    (let ((descendants nil)
                          (queue (list id)))
                      (while queue
                        (let ((parent (pop queue)))
                          (dolist (entry drover-opencode-test-entries)
                            (when (equal (plist-get entry :parent-id) parent)
                              (setq descendants (append descendants (list entry))
                                    queue (append queue (list (plist-get entry :id))))))))
                      descendants)))
                 ((symbol-function 'opencode-state-status) #'drover-opencode-test--status)
                 ((symbol-function 'opencode-state-since) #'drover-opencode-test--since)
                 ((symbol-function 'opencode-state-cache)
                  (lambda (id) (cdr (assoc id drover-opencode-test-caches))))
                 ((symbol-function 'opencode-state-ensure) (drover-opencode-test--recorder 'opencode-state-ensure))
                 ;; No request goes to a service: one a test does not stub is noted.
                 ((symbol-function 'opencode-request) (drover-opencode-test--recorder 'opencode-request))
                 ((symbol-function 'drover-git-branch)
                  (lambda (directory) (cdr (assoc directory drover-opencode-test-branches))))
                 ((symbol-function 'opencode-model-display)
                  (lambda (model &optional directory)
                    (format "%s in %s" (alist-get 'id model) directory)))
                 ((symbol-function 'opencode-variant-display)
                  (lambda (model &optional _directory)
                    (if-let* ((variant (alist-get 'variant model))
                              ((not (equal variant "default"))))
                        (propertize variant 'face 'success 'help-echo "Variant: selected")
                      (propertize "medium" 'face 'shadow 'help-echo "Variant: default"))))
                 ((symbol-function 'opencode-provider-display)
                  (lambda (provider &optional _directory)
                    (propertize (concat "icon-" provider) 'help-echo (concat "Provider: " provider))))
                 ((symbol-function 'opencode-agent-display)
                  (lambda (agent &optional directory)
                    (propertize (format "%s in %s" agent directory) 'face 'bold)))
                 ((symbol-function 'opencode-provider-info)
                  (lambda (provider &optional _directory)
                    (and (equal provider "anthropic") '((id . "anthropic") (name . "Anthropic")))))
                 ((symbol-function 'opencode-context-usage)
                  (lambda (tokens _model &optional _directory)
                    (list :tokens tokens :limit 200000 :fraction (/ tokens 200000.0)
                          :tier (and (>= tokens 180000) '(near 200000 "2×")))))
                 ((symbol-function 'opencode-state-context)
                  (lambda (id)
                    (push (list 'opencode-state-context id) drover-opencode-test-calls)
                    (plist-get (seq-find (lambda (entry) (equal (plist-get entry :id) id))
                                         drover-opencode-test-entries)
                               :context)))
                 ((symbol-function 'opencode-fetch-projects)
                  (lambda (callback &optional else)
                    (setq drover-opencode-test-fetches
                          (append drover-opencode-test-fetches (list (cons callback else))))))
                 ;; Both sides normalized, as the real one has them: on Windows
                 ;; a location the service told is C:/..., a project's /...
                 ((symbol-function 'opencode-project-for-directory)
                  (lambda (projects directory)
                    (let ((directory (opencode-normalize-directory directory)))
                      (seq-find (lambda (project)
                                  (seq-some (lambda (root)
                                              (string-prefix-p (opencode-normalize-directory root) directory))
                                            (cons (alist-get 'canonical project) (alist-get 'sandboxes project))))
                                projects))))
                 ((symbol-function 'opencode-project-name)
                  (lambda (project)
                    (or (alist-get 'name project)
                        (file-name-nondirectory (directory-file-name (alist-get 'canonical project))))))
                 ((symbol-function 'opencode-events-register)
                  (lambda (type function)
                    (setq drover-opencode-test-handlers
                          (append drover-opencode-test-handlers (list (cons type function))))))
                 ((symbol-function 'opencode-events-unregister) (drover-opencode-test--recorder 'opencode-events-unregister))
                 ((symbol-function 'opencode-session-open-by-id) (drover-opencode-test--recorder 'opencode-session-open-by-id))
                 ((symbol-function 'opencode-session-fetch)
                  (lambda (id callback &optional directory _else)
                    (push (list 'opencode-session-fetch id directory) drover-opencode-test-calls)
                    (setq drover-opencode-test-fetched callback)))
                 ((symbol-function 'opencode-session-open)
                  (lambda (info &rest arguments)
                    (push (append (list 'opencode-session-open (alist-get 'id info) (selected-window)) arguments)
                          drover-opencode-test-calls)))
                 ((symbol-function 'opencode-respond-session) (drover-opencode-test--recorder 'opencode-respond-session))
                 ((symbol-function 'opencode-session-interrupt)
                  (drover-opencode-test--confirmer 'opencode-session-interrupt t))
                 ((symbol-function 'opencode-session-archive)
                  (lambda (id &optional restore then else)
                    (push (if restore (list 'opencode-session-archive id t) (list 'opencode-session-archive id))
                          drover-opencode-test-calls)
                    (push (list id restore then else) drover-opencode-test-archives)))
                 ((symbol-function 'opencode-session-view) (drover-opencode-test--confirmer 'opencode-session-view 'none))
                 ((symbol-function 'opencode-session-last-reply)
                  (lambda (id callback &rest arguments)
                    (push (append (list 'opencode-session-last-reply id) arguments) drover-opencode-test-calls)
                    (funcall callback (concat "Last reply of " id))))
                 ((symbol-function 'opencode-session-last-turn)
                  (lambda (id callback)
                    (push (list 'opencode-session-last-turn id) drover-opencode-test-calls)
                    (funcall callback (list :prompt (concat "Prompt of " id) :reply "Done"
                                            :changes '(("a.el" 3 1))))))
                 ((symbol-function 'opencode-session-create) (drover-opencode-test--recorder 'opencode-session-create))
                 ((symbol-function 'opencode-rename-session) (drover-opencode-test--recorder 'opencode-rename-session))
                 ((symbol-function 'opencode-session-delete)
                  (drover-opencode-test--confirmer 'opencode-session-delete 'none))
                 ((symbol-function 'opencode-session-fork) (drover-opencode-test--recorder 'opencode-session-fork))
                 ((symbol-function 'opencode-session-compact) (drover-opencode-test--recorder 'opencode-session-compact)))
         (unwind-protect
             (progn (drover-opencode--register) ,@body)
           (when (timerp drover--change-timer)
             (cancel-timer drover--change-timer)))))))

(defun drover-opencode-test-answer-projects (&optional projects)
  "Answer the oldest pending projects fetch with PROJECTS.
PROJECTS defaults to `drover-opencode-test-projects'."
  (let ((fetch (pop drover-opencode-test-fetches)))
    (should fetch)
    (funcall (car fetch) (or projects drover-opencode-test-projects))))

(defun drover-opencode-test-fail-projects ()
  "Fail the oldest pending projects fetch."
  (let ((fetch (pop drover-opencode-test-fetches)))
    (should fetch)
    (funcall (cdr fetch) 'opencode-error)))

(defun drover-opencode-test-handler (type)
  "Return the event handler registered for TYPE."
  (cdr (assoc type drover-opencode-test-handlers)))

(defvar drover-opencode-test-caches nil
  "Alist of session IDs and their registry cache, for `opencode-state-cache'.")

(defun drover-opencode-test-session (id)
  "Return the drover session ID of the OpenCode backend."
  (drover-find 'opencode id))

(defun drover-opencode-test-entry (id &rest properties)
  "Return a registry entry ID with PROPERTIES, which override the defaults."
  (append (list :id id) properties
          (list :title (concat "Title " id) :directory "/work/drover/"
                :project-id "prj_drover" :created 10.0 :updated 20.0)))

;;;; Briefs above the input

(ert-deftest drover-opencode-test-brief-above-input ()
  "An idle session buffer shows its session's brief just above its input, anew as it changes."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let* ((brief "Done: first")
           (story nil)
           (drover-brief-function
            (lambda (record)
              (if (and brief (equal (drover-session-id record) "ses_1"))
                  (let ((copy (drover-copy-record record)))
                    (setf (drover-session-brief copy) brief
                          (drover-session-brief-recap copy) "A recap."
                          (drover-session-brief-session copy) story)
                    copy)
                record)))
           (drover-brief--buffers (make-hash-table :test #'eq :weakness 'key))
           (opencode-session-summary-function #'drover-opencode-brief)
           (opencode-session-summary-icon "※"))
      (add-hook 'drover-changed-hook #'drover-brief--changed)
      (drover-opencode-test-with-buffers '("")
        (with-current-buffer (car buffers)
          (drover-opencode--setup-session-buffer)
          (drover-changed-now)
          (opencode-show-prompt)
          (opencode-session-summary-update)
          ;; Text just before the idle prompt: the line on the turn and its recap.
          (should (equal (opencode-session-summary-string) "※ Done: first\n  A recap.\n\n"))
          (should (= (+ (opencode-idle-start) (length (opencode-session-summary-string)))
                     (marker-position opencode--prompt-start)))
          ;; What was written of the whole session shows instead, without the buffer asking.
          (setq story "Fixing the build: the linker flags are fixed; next, the tests.")
          (drover-backend-changed 'opencode "ses_1")
          (drover-changed-now)
          (should (equal (opencode-session-summary-string)
                         "※ Fixing the build: the linker flags are fixed; next, the tests.\n\n"))
          ;; Gone as the session works again.
          (setq brief nil)
          (drover-backend-changed 'opencode "ses_1")
          (drover-changed-now)
          (should-not (opencode-session-summary-string)))))))

;;;; Registration

(ert-deftest drover-opencode-test-registered-on-load ()
  (should (assq 'opencode (default-value 'drover--backends))))

(ert-deftest drover-opencode-test-backend-properties ()
  (drover-opencode-test-with nil
    (should (equal (drover-backends) '(opencode)))
    (should (equal (drover-backend-label 'opencode) "OpenCode"))
    (should (equal (drover-backend-engines 'opencode) '(opencode)))
    (let ((session (drover-session-create :backend 'opencode :id "ses_1")))
      (dolist (operation '(:start :sessions :open :respond :interrupt :archive :mark-seen :preview :new
                                  :buffer :rename :delete :fork :compact :history :prefetch :recap
                                  :create :check :waits :apply-options :send :options))
        (should (drover-supports-p session operation)))
      ;; A running session can change all three.
      (should-not (drover-supports-p session :settable)))))

;;;; Mapping

(ert-deftest drover-opencode-test-maps-every-field ()
  (drover-opencode-test-with
      (list (list :id "ses_1" :title "Fix the build" :directory "/work/drover/"
                  :project-id "prj_drover" :parent-id "ses_0" :agent "build"
                  :model '((id . "claude-opus") (providerID . "anthropic") (variant . "high"))
                  :context 190000 :running t :retry nil
                  :requests '((:kind permission :id "per_1" :summary "bash: make test" :time 100.5)
                              (:kind question :id "frm_1" :summary "Which branch?" :time 110.0))
                  :outcome nil :error nil :idle 50.0 :viewed 50.0 :archived nil
                  :created 10.0 :updated 130.0 :started 90.0 :activity 120.25))
    (drover-start)
    (drover-opencode-test-answer-projects)
    (let ((session (car (drover-sessions))))
      (should (drover-session-p session))
      (should (eq (drover-session-backend session) 'opencode))
      (should (equal (drover-session-id session) "ses_1"))
      ;; The backend's identifiers are the engine's.
      (should (eq (drover-session-engine session) 'opencode))
      (should (equal (drover-session-engine-id session) "ses_1"))
      (should (equal (drover-session-title session) "Fix the build"))
      (should (equal (drover-session-directory session) "/work/drover/"))
      (should (equal (drover-session-project session) "Drover"))
      (should (equal (drover-session-branch session) "main"))
      (should (equal (drover-session-parent session) "ses_0"))
      (should (eq (drover-session-status session) 'waiting))
      (should (equal (drover-session-requests session)
                     '((:kind permission :summary "bash: make test" :id "per_1")
                       (:kind question :summary "Which branch?" :id "frm_1"))))
      (should (eql (drover-session-since session) 100.5))
      ;; Its turns' activity, not the service's time of its last change.
      (should (eql (drover-session-updated session) 120.25))
      (should (eql (drover-session-created session) 10.0))
      ;; The registry knows nothing of prompt caches yet.
      (should-not (drover-session-cache-expires session))
      (should-not (drover-session-cache-ttl session))
      (should (equal (drover-session-agent session) "build"))
      ;; What it runs, as opencode.el's displays show it in its directory,
      ;; without their properties: drover draws its own.
      (should (equal (drover-session-model session) "claude-opus in /work/drover/"))
      (should (equal-including-properties (drover-session-effort session) "high"))
      (should-not (drover-session-effort-default session))
      (should (equal-including-properties (drover-session-provider session) "icon-anthropic"))
      (should (equal (drover-session-provider-name session) "Anthropic"))
      (should (eql (drover-session-context-tokens session) 190000))
      (should (eql (drover-session-context-limit session) 200000))
      (should (equal (drover-session-context-tier session) '(near 200000 "2×")))
      (should (= (drover-session-context-fraction session) 0.95))
      ;; The size is the one the registry knows: the record asks nothing.
      (should-not (assq 'opencode-state-context drover-opencode-test-calls))
      (should-not (drover-session-detail session))
      (should (equal (drover-session-summary session) "permit: bash: make test")))))

(ert-deftest drover-opencode-test-maps-estimated-context ()
  "A context the service estimated after a compaction is told so, until measured."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :model '((id . "claude-opus") (providerID . "anthropic"))
                                        :context 40000 :context-estimated t)
            (drover-opencode-test-entry "ses_2" :model '((id . "claude-opus") (providerID . "anthropic"))
                                        :context 40000))
    (let ((estimated (drover-opencode-test-session "ses_1"))
          (measured (drover-opencode-test-session "ses_2")))
      (should (eql (drover-session-context-tokens estimated) 40000))
      (should (drover-session-context-estimated estimated))
      (should (string-prefix-p "~40k of 200k" (drover-session-context-description estimated)))
      (should-not (drover-session-context-estimated measured))
      ;; The next step measures it: the registry clears the flag.
      (setq drover-opencode-test-entries
            (list (drover-opencode-test-entry "ses_1" :model '((id . "claude-opus") (providerID . "anthropic"))
                                              :context 52000)))
      (should-not (drover-session-context-estimated (drover-opencode-test-session "ses_1"))))))

(ert-deftest drover-opencode-test-maps-missing-fields ()
  (drover-opencode-test-with (list (list :id "ses_1" :created 10.0 :updated 20.0))
    (cl-letf (((symbol-function 'drover-git-branch) (lambda (_) (error "No directory to read")))
              ((symbol-function 'opencode-model-display) (lambda (&rest _) (error "No model to show")))
              ((symbol-function 'opencode-variant-display) (lambda (&rest _) (error "No model to show")))
              ((symbol-function 'opencode-provider-display) (lambda (&rest _) (error "No provider")))
              ((symbol-function 'opencode-context-usage) (lambda (&rest _) (error "No context"))))
      (let ((session (car (drover-sessions))))
        (should (equal (drover-session-id session) "ses_1"))
        (should-not (drover-session-title session))
        (should-not (drover-session-directory session))
        (should-not (drover-session-project session))
        (should-not (drover-session-branch session))
        (should-not (drover-session-parent session))
        (should (eq (drover-session-status session) 'idle))
        (should-not (drover-session-requests session))
        (should-not (drover-session-since session))
        (should-not (drover-session-agent session))
        (should-not (drover-session-model session))
        (should-not (drover-session-effort session))
        (should-not (drover-session-provider session))
        (should-not (drover-session-provider-name session))
        (should-not (drover-session-context-tokens session))
        (should-not (drover-session-context-limit session))
        (should-not (drover-session-detail session))))))

(ert-deftest drover-opencode-test-status-working ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1" :running t :started 90.0))
    (let ((session (drover-opencode-test-session "ses_1")))
      (should (eq (drover-session-status session) 'working))
      (should (eql (drover-session-since session) 90.0))
      (should-not (drover-session-detail session)))))

(ert-deftest drover-opencode-test-status-retrying ()
  (let ((at 1800000000.0))
    (drover-opencode-test-with
        (list (drover-opencode-test-entry "ses_1" :running t :started 90.0
                                          :retry (list :attempt 2 :at at :message "Rate limited"))
              (drover-opencode-test-entry "ses_2" :running t :started 95.0
                                          :retry (list :attempt 1 :at at)))
      (let ((session (drover-opencode-test-session "ses_1")))
        (should (eq (drover-session-status session) 'retrying))
        (should (eql (drover-session-since session) 90.0))
        (should (equal (drover-session-detail session)
                       (format "retry 2 at %s: Rate limited" (format-time-string "%H:%M" at))))
        (should (string-match-p "\\`retry 2 at [0-2][0-9]:[0-5][0-9]: Rate limited\\'"
                                (drover-session-detail session)))
        (should (equal (drover-session-summary session) (drover-session-detail session))))
      (should (equal (drover-session-detail (drover-opencode-test-session "ses_2"))
                     (format "retry 1 at %s" (format-time-string "%H:%M" at)))))))

(ert-deftest drover-opencode-test-status-retrying-time-zone ()
  (let ((zone (getenv "TZ")))
    (unwind-protect
        (progn
          (set-time-zone-rule "UTC")
          (drover-opencode-test-with
              (list (drover-opencode-test-entry "ses_1" :running t
                                                :retry '(:attempt 3 :at 1800000000.0 :message "Overloaded")))
            (should (equal (drover-session-detail (drover-opencode-test-session "ses_1"))
                           "retry 3 at 08:00: Overloaded"))))
      (set-time-zone-rule zone))))

(ert-deftest drover-opencode-test-status-failed ()
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :idle 70.0 :viewed 60.0 :outcome 'failed
                                        :error "Provider returned 500"))
    (let ((session (drover-opencode-test-session "ses_1")))
      (should (eq (drover-session-status session) 'failed))
      (should (eql (drover-session-since session) 70.0))
      (should (equal (drover-session-detail session) "Provider returned 500")))))

(ert-deftest drover-opencode-test-status-done ()
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :idle 70.0 :outcome 'succeeded
                                        :error "An older failure"))
    (let ((session (drover-opencode-test-session "ses_1")))
      (should (eq (drover-session-status session) 'done))
      (should (eql (drover-session-since session) 70.0))
      ;; The error belongs to an earlier turn.
      (should-not (drover-session-detail session)))))

(ert-deftest drover-opencode-test-status-idle ()
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :idle 70.0 :viewed 70.0 :outcome 'failed :error "Seen"))
    (let ((session (drover-opencode-test-session "ses_1")))
      (should (eq (drover-session-status session) 'idle))
      (should-not (drover-session-since session))
      (should-not (drover-session-detail session)))))

(ert-deftest drover-opencode-test-status-jobs-left-running ()
  "A turn that ended with background jobs running is done, then idle; the jobs are its work.
While a turn runs or waits for the user, its jobs are that turn's."
  (let ((jobs '(((id . "ses_child") (kind . "subagent") (title . "Android client items")
                 (description . "Inspect")) ((id . "sh_1") (kind . "shell") (command . "npm run dev"))
                ((id . "img_1") (kind . "image")))))
    (drover-opencode-test-with
        (list (drover-opencode-test-entry "ses_1" :idle 70.0 :outcome 'succeeded :jobs jobs)
              (drover-opencode-test-entry "ses_2" :idle 70.0 :viewed 70.0 :outcome 'failed :error "Seen"
                                          :jobs (cdr jobs))
              (drover-opencode-test-entry "ses_3" :running t :started 90.0 :jobs jobs)
              (drover-opencode-test-entry "ses_4" :idle 70.0 :jobs jobs
                                          :requests '((:kind question :summary "Which?" :time 80.0))))
      (let ((session (drover-opencode-test-session "ses_1")))
        (should (eq (drover-session-status session) 'done))
        (should (eql (drover-session-since session) 70.0))
        (should (equal (drover-session-background session) '("Android client items" "npm run dev" "image")))
        (should (equal (drover-session-detail session)
                       "Waiting for 3 tasks in the background: Android client items, npm run dev, image"))
        (should (drover-session-busy-p session)))
      (let ((session (drover-opencode-test-session "ses_2")))
        (should (eq (drover-session-status session) 'idle))
        (should (equal (drover-session-background session) '("npm run dev" "image"))))
      (dolist (id '("ses_3" "ses_4"))
        (let ((session (drover-opencode-test-session id)))
          (should (memq (drover-session-status session) '(working waiting)))
          (should-not (drover-session-background session)))))))

(ert-deftest drover-opencode-test-first-prompts ()
  "OpenCode's first prompts are read from its database, each session's first of the user's."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (let* ((directory (make-temp-file "drover-oc-first" t))
         (drover-opencode-database (expand-file-name "opencode.db" directory))
         (drover-opencode--first-prompts (make-hash-table :test #'equal))
         (drover-opencode--first-prompts-read nil)
         (now (* 1000 (floor (float-time)))))
    (unwind-protect
        (let ((db (sqlite-open drover-opencode-database)))
          (sqlite-execute db "CREATE TABLE session_message (id text PRIMARY KEY, session_id text, type text, seq integer, time_created integer, time_updated integer, data text)")
          (pcase-dolist (`(,id ,session ,type ,seq ,text)
                         `(("m1" "ses_a" "user" 1 "Work on [[id:T1][Fix]]. Plan it.")
                           ("m2" "ses_a" "user" 3 "Then [[id:T2][other]]")
                           ("m3" "ses_b" "user" 1 "Hello")
                           ("m5" "ses_c" "assistant" 1 "[[id:T4][x]]")))
            (sqlite-execute db "INSERT INTO session_message VALUES (?, ?, ?, ?, ?, ?, ?)"
                            (list id session type seq now now (json-serialize `((text . ,text))))))
          (sqlite-close db)
          (should (drover-opencode-read-first-prompts 60))
          (cl-flet ((first (id) (drover-opencode--first-prompt
                                 (drover-session-create :backend 'opencode :id id :engine 'opencode :engine-id id))))
            (should (equal (first "ses_a") "Work on [[id:T1][Fix]]. Plan it."))
            (should (equal (first "ses_b") "Hello"))
            (should-not (first "ses_c")))
          ;; Read again: nothing new.
          (should-not (drover-opencode-read-first-prompts 60)))
      (delete-directory directory t))))

(ert-deftest drover-opencode-test-first-reply ()
  "The reply to a first prompt is the last text before the second, from its parts or its message."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (let* ((directory (make-temp-file "drover-oc-reply" t))
         (drover-opencode-database (expand-file-name "opencode.db" directory)))
    (unwind-protect
        (let ((db (sqlite-open drover-opencode-database)))
          (sqlite-execute db "CREATE TABLE session_message (id text PRIMARY KEY, session_id text, type text, seq integer, time_created integer, time_updated integer, data text)")
          (pcase-dolist (`(,id ,session ,type ,seq ,data)
                         `(("m1" "ses_a" "user" 1 ((text . "Can you investigate https://slack/x")))
                           ("m2" "ses_a" "assistant" 2 ((content . [((type . "text") (text . "Let me read it."))])))
                           ("m3" "ses_a" "assistant" 3 ((content . [])))
                           ("m4" "ses_a" "user" 4 ((text . "post it")))
                           ("m5" "ses_a" "assistant" 5 ((content . [((type . "text") (text . "Posted."))])))
                           ("m6" "ses_b" "user" 1 ((text . "Hello")))
                           ("m7" "ses_b" "assistant" 2 ((content . [((type . "text") (text . "Hi."))])))
                           ("m8" "ses_c" "user" 1 ((text . "Run it")))
                           ("m9" "ses_c" "assistant" 2 ((content . [((type . "tool") (name . "shell"))])))
                           ("m10" "ses_c" "user" 3 ((text . "Again")))))
            (sqlite-execute db "INSERT INTO session_message VALUES (?, ?, ?, ?, ?, ?, ?)"
                            (list id session type seq 0 0 (json-serialize data))))
          ;; Without the table of parts, the text in the message itself.
          (should (equal (drover-opencode-first-reply "ses_a") "Let me read it."))
          (sqlite-execute db "CREATE TABLE session_part (message_id text, session_id text, ordinal integer, type text, call_id text, time_created integer, time_updated integer, data text)")
          (pcase-dolist (`(,message ,ordinal ,type ,text)
                         '(("m3" 0 "reasoning" "Thinking it over")
                           ("m3" 1 "text" "Sam asks which stopgap")
                           ("m3" 2 "text" "Product Security prefers.")))
            (sqlite-execute db "INSERT INTO session_part VALUES (?, ?, ?, ?, NULL, 0, 0, ?)"
                            (list message "ses_a" ordinal type (json-serialize `((type . ,type) (text . ,text))))))
          (sqlite-close db)
          (should (equal (drover-opencode-first-reply "ses_a") "Sam asks which stopgap\nProduct Security prefers."))
          (should (equal (drover-opencode--first-reply
                          (drover-session-create :backend 'opencode :id "ses_a" :engine 'opencode :engine-id "ses_a"))
                         "Sam asks which stopgap\nProduct Security prefers."))
          ;; A single prompt yet: its turn tells the reply.
          (should-not (drover-opencode-first-reply "ses_b"))
          ;; A first turn without text.
          (should (eq (drover-opencode-first-reply "ses_c") 'none))
          (should-not (drover-opencode-first-reply "ses_none")))
      (delete-directory directory t))))

;; A command its call gave a timeout, which the service moved to the
;; background as it passed, runs as a job; one the call ran in the
;; background from the start has no timeout.
(ert-deftest drover-opencode-test-shell-calls ()
  "The shell jobs of a session tell their calls' timeouts, read once from the database."
  (skip-unless (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
  (let* ((directory (make-temp-file "drover-oc-calls" t))
         (drover-opencode-database (expand-file-name "opencode.db" directory))
         (drover-opencode--shell-calls (make-hash-table :test #'equal))
         (start 1790000000000)
         (jobs `(((kind . "shell") (id . "sh_moved") (shellID . "sh_moved") (status . "running")
                  (command . "make test") (time (started . ,start)))
                 ((kind . "shell") (id . "sh_bg") (shellID . "sh_bg") (status . "running")
                  (command . "npm run dev") (time (started . ,start)))
                 ((kind . "shell") (id . "sh_default") (shellID . "sh_default") (status . "running")
                  (command . "sleep 999") (time (started . ,start)))
                 ((kind . "subagent") (id . "ses_child") (status . "running") (time (started . ,start))))))
    (unwind-protect
        (let ((db (sqlite-open drover-opencode-database)))
          (sqlite-execute db "CREATE TABLE session_message (id text PRIMARY KEY, session_id text, type text, seq integer, time_created integer, time_updated integer, data text)")
          (sqlite-execute db "CREATE TABLE session_part (message_id text, session_id text, ordinal integer, type text, call_id text, time_created integer, time_updated integer, data text)")
          (sqlite-execute db "INSERT INTO session_message VALUES ('m1', 'ses_a', 'assistant', 1, ?, 0, '{}')"
                          (list (- start 5000)))
          (pcase-dolist (`(,ordinal ,shell ,input)
                         `((0 "sh_moved" ((command . "make test") (timeout . 600000)))
                           (1 "sh_bg" ((command . "npm run dev") (background . t)))
                           (2 "sh_default" ((command . "sleep 999")))))
            (sqlite-execute db "INSERT INTO session_part VALUES ('m1', 'ses_a', ?, 'tool', NULL, 0, 0, ?)"
                            (list ordinal (json-serialize
                                           `((type . "tool") (name . "shell")
                                             (state (status . "completed") (input . ,input)
                                                    (metadata (status . "running") (shellID . ,shell)))
                                             (time (created . ,(- start 100)) (ran . ,(+ start 20))))))))
          (sqlite-close db)
          (cl-letf (((symbol-function 'opencode-state-get) (lambda (_id) (list :jobs jobs))))
            (let ((session (drover-session-create :backend 'opencode :id "ses_a" :engine 'opencode
                                                  :engine-id "ses_a")))
              (should (equal (drover-opencode--shell-calls session)
                             `((:id "sh_moved" :command "make test" :started ,(/ (+ start 20) 1000.0) :timeout 600.0)
                               (:id "sh_default" :command "sleep 999" :started ,(/ (+ start 20) 1000.0)
                                    :timeout 120))))
              ;; Read once: the database gone, the calls are known still.
              (delete-file drover-opencode-database)
              (should (length= (drover-opencode--shell-calls session) 2)))))
      (delete-directory directory t))))

(ert-deftest drover-opencode-test-every-entry-in-order ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1")
                                   (drover-opencode-test-entry "ses_2")
                                   (drover-opencode-test-entry "ses_3"))
    (should (equal (mapcar #'drover-session-id (drover-sessions)) '("ses_1" "ses_2" "ses_3")))))

(ert-deftest drover-opencode-test-records-made-once ()
  "A session listed again of the same inputs is the record made before."
  (let ((entries (list (drover-opencode-test-entry "ses_1" :agent "build")
                       (drover-opencode-test-entry "ses_2" :directory "/work/opencode/"))))
    (drover-opencode-test-with entries
      (let ((made 0))
        (cl-letf* ((make (symbol-function 'drover-opencode--session))
                   ((symbol-function 'drover-opencode--session)
                    (lambda (entry) (cl-incf made) (funcall make entry))))
          (let ((first (drover-opencode--sessions)))
            (should (= made 2))
            (should (equal (mapcar #'drover-opencode--listed entries) first))
            (cl-flet ((again ()
                        (let ((records (drover-opencode--sessions)))
                          (prog1 (list (eq (nth 0 records) (nth 0 first))
                                       (eq (nth 1 records) (nth 1 first)))
                            (setq first records)))))
              (should (equal (again) '(t t)))
              (should (= made 2))
              ;; By id, as a change reported.
              (should (eq (drover-opencode--session-by-id "ses_2") (nth 1 first)))
              ;; The registry's entry replaced: that session alone.
              (setcar drover-opencode-test-entries
                      (drover-opencode-test-entry "ses_1" :agent "build" :title "Renamed"))
              (should (equal (again) '(nil t)))
              (should (equal (drover-session-title (nth 0 first)) "Renamed"))
              ;; Replaced by an equal entry, it is the same.
              (setcar drover-opencode-test-entries
                      (drover-opencode-test-entry "ses_1" :agent "build" :title "Renamed"))
              (should (equal (again) '(t t)))
              ;; Its prompt cache, its branch.
              (let ((drover-opencode-test-caches '(("ses_1" :expires 1000.0 :ttl 300.0))))
                (should (equal (again) '(nil t))))
              (should (equal (again) '(nil t)))
              (let ((drover-opencode-test-branches '(("/work/drover/" . "main") ("/work/opencode/" . "next"))))
                (should (equal (again) '(t nil)))
                (should (equal (drover-session-branch (nth 1 first)) "next")))
              (should (equal (again) '(t nil)))
              ;; The projects fetched, and the catalogs, for every session.
              (let ((drover-opencode--projects (list '((id . "prj_drover") (name . "Drover")))))
                (should (equal (again) '(nil nil))))
              (should (equal (again) '(nil nil)))
              (let ((opencode-catalog-generation (1+ opencode-catalog-generation)))
                (should (equal (again) '(nil nil))))
              (should (equal (again) '(nil nil)))
              (should (equal (again) '(t t)))
              ;; Gone from the registry, it is forgotten.
              (setq drover-opencode-test-entries (list (car drover-opencode-test-entries)))
              (drover-opencode--sessions)
              (should (equal (hash-table-keys (cdr drover-opencode--made)) '("ses_1")))
              ;; Another version of the records: all made anew.
              (setcar drover-opencode--made '((drover-session . stale)))
              (setq made 0)
              (drover-opencode--sessions)
              (should (= made 1)))))))))

(ert-deftest drover-opencode-test-registry-is-authoritative ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1" :title "Before"))
    (should (equal (drover-session-title (drover-opencode-test-session "ses_1")) "Before"))
    (setq drover-opencode-test-entries (list (drover-opencode-test-entry "ses_1" :title "After" :running t)
                                             (drover-opencode-test-entry "ses_2")))
    (should (equal (drover-session-title (drover-opencode-test-session "ses_1")) "After"))
    (should (eq (drover-session-status (drover-opencode-test-session "ses_1")) 'working))
    (should (drover-opencode-test-session "ses_2"))
    (setq drover-opencode-test-entries nil)
    (should-not (drover-sessions))))

(ert-deftest drover-opencode-test-session-by-id ()
  "A session reported changed is read from its registry entry alone, as the registry lists it."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1" :title "One")
                                   (drover-opencode-test-entry "ses_2" :title "Two"))
    (drover-index)
    ;; Registering reported the backend changed.
    (drover-changed-now)
    (let ((listed 0))
      (cl-letf* ((sessions (symbol-function 'opencode-state-sessions))
                 ((symbol-function 'opencode-state-sessions)
                  (lambda (&rest arguments) (cl-incf listed) (apply sessions arguments))))
        (setq drover-opencode-test-entries (list (drover-opencode-test-entry "ses_1" :title "Renamed")
                                                 (drover-opencode-test-entry "ses_2" :title "Two")))
        (drover-opencode--updated "ses_1")
        (drover-changed-now)
        (should (zerop listed))
        (should (equal (drover-session-title (drover-index-session '(opencode . "ses_1"))) "Renamed"))
        ;; Archived, it leaves the sessions listed.
        (setq drover-opencode-test-entries (list (drover-opencode-test-entry "ses_1" :archived 1.0)
                                                 (drover-opencode-test-entry "ses_2" :title "Two")))
        (drover-opencode--updated "ses_1")
        (drover-changed-now)
        (should-not (drover-index-session '(opencode . "ses_1")))
        (should (equal (mapcar #'drover-session-key (drover-index-sessions))
                       (mapcar #'drover-session-key (drover-sessions))))
        ;; A session the registry no longer holds is gone.
        (should-not (drover-opencode--session-by-id "ses_3"))))))

(ert-deftest drover-opencode-test-model-in-session-location ()
  "Catalogs belong to a location: a session's own, else the current directory."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :directory "/work/opencode/" :model '((id . "gpt")))
            (drover-opencode-test-entry "ses_2" :directory nil :model '((id . "gpt"))))
    (should (equal (drover-session-model (drover-opencode-test-session "ses_1")) "gpt in /work/opencode/"))
    (let ((default-directory "/elsewhere/"))
      (should (equal (drover-session-model (drover-opencode-test-session "ses_2")) "gpt in /elsewhere/")))))

(ert-deftest drover-opencode-test-default-effort ()
  "An effort the session did not choose is the model's default, which lists dim."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1" :model '((id . "gpt") (providerID . "openai")))
            (drover-opencode-test-entry "ses_2" :model '((id . "gpt") (providerID . "openai")
                                                         (variant . "default")))
            (drover-opencode-test-entry "ses_3" :model '((id . "gpt") (providerID . "openai")
                                                         (variant . "low"))))
    (dolist (id '("ses_1" "ses_2"))
      (let ((session (drover-opencode-test-session id)))
        (should (equal (drover-session-effort session) "medium"))
        (should (drover-session-effort-default session))))
    (let ((session (drover-opencode-test-session "ses_3")))
      (should (equal (drover-session-effort session) "low"))
      (should-not (drover-session-effort-default session)))
    ;; A provider without a catalog name goes by its identifier.
    (should (equal (drover-session-provider-name (drover-opencode-test-session "ses_1")) "openai"))))

(defconst drover-opencode-test--displays
  (mapcar (lambda (function) (cons function (symbol-function function)))
          '(opencode-model-display opencode-variant-display opencode-provider-display
                                   opencode-provider-info opencode-context-usage
                                   opencode-agent-display))
  "The displays of opencode.el, as loaded, before tests stub them.")

(defvar drover-opencode-test--catalog-changes 0
  "How many times tests changed opencode.el's catalogs.")

(defmacro drover-opencode-test-with-catalogs (catalogs &rest body)
  "Run BODY with opencode.el's real displays reading CATALOGS.
CATALOGS is non-nil for the fixture catalogs to be cached, nil for
none: opencode.el's public catalog functions are stubbed, so that
nothing is fetched."
  (declare (indent 1) (debug t))
  `(let ((cached ,catalogs)
         (stubs (mapcar (lambda (entry) (cons (car entry) (symbol-function (car entry))))
                        drover-opencode-test--displays))
         ;; Catalogs arriving or forgotten change their generation.
         (opencode-catalog-generation (cl-incf drover-opencode-test--catalog-changes)))
     (unwind-protect
         (progn
           (dolist (entry drover-opencode-test--displays)
             (fset (car entry) (cdr entry)))
           (cl-letf (((symbol-function 'opencode-catalog-ensure) #'ignore)
                     ((symbol-function 'opencode-catalog-cached-p) (lambda (&rest _) cached))
                     ((symbol-function 'opencode-catalog)
                      (lambda (kind &optional _directory)
                        (and cached (pcase kind
                                      ('model drover-opencode-fixtures-models)
                                      ('provider drover-opencode-fixtures-providers)
                                      ('agent drover-opencode-fixtures-agents))))))
             ,@body))
       (dolist (entry stubs)
         (fset (car entry) (cdr entry))))))

(ert-deftest drover-opencode-test-real-displays ()
  "A session shows what it runs as opencode.el's mode line does, once catalogs arrive."
  (let ((entries (list (drover-opencode-test-entry "ses_1" :context 190000 :agent "build"
                                                   :model '((id . "claude-opus-5-5") (providerID . "anthropic")
                                                            (variant . "max")))
                       (drover-opencode-test-entry "ses_2" :context 8400 :agent "plan"
                                                   :model '((id . "gpt-5.5") (providerID . "openai")))
                       (drover-opencode-test-entry "ses_3" :context 1000
                                                   :model '((id . "retired") (providerID . "acme"))))))
    (drover-opencode-test-with entries
      (drover-opencode-test-with-catalogs t
        (let ((opus (drover-opencode-test-session "ses_1"))
              (gpt (drover-opencode-test-session "ses_2"))
              (retired (drover-opencode-test-session "ses_3")))
          ;; Compact, as the mode line names it.
          (should (equal (drover-session-model opus) "Opus 5.5"))
          (should (equal (drover-session-effort opus) "max"))
          (should-not (drover-session-effort-default opus))
          (should (equal (drover-session-provider opus) "\uec82"))
          (should-not (text-properties-at 0 (drover-session-provider opus)))
          (should (equal (drover-session-provider-name opus) "Anthropic"))
          ;; Past 90% of the 200k tier of its pricing, of a 1M context.
          (should (eql (drover-session-context-tokens opus) 190000))
          (should (eql (drover-session-context-limit opus) 1000000))
          (should (equal (drover-session-context-tier opus) '(near 200000 "2×")))
          ;; The effort a request without one sends.
          (should (equal (drover-session-model gpt) "GPT-5.5"))
          (should (equal (drover-session-effort gpt)
                         (symbol-name (drover-model-default-variant
                                       (drover-opencode-fixtures-model "openai" "gpt-5.5")))))
          (should (drover-session-effort-default gpt))
          (should (equal (drover-session-provider gpt) "\uec81"))
          (should (equal (drover-session-provider-name gpt) "OpenAI"))
          (should-not (drover-session-context-limit gpt))
          ;; A model the catalog lost goes by its identifier; its
          ;; provider by a generic icon and its identifier.
          (should (equal (drover-session-model retired) "retired"))
          (should-not (drover-session-effort retired))
          (should (equal (drover-session-provider retired) "\U000F048D acme"))
          (should (equal (drover-session-provider-name retired) "acme"))
          ;; The agent as the mode line draws it: its catalog name, bold,
          ;; in its colour, else a face of its own among the primary ones.
          (dolist (session (list opus gpt))
            (should (equal-including-properties
                     (drover-session-agent-display session)
                     (opencode-agent-display (drover-session-agent session) "/work/drover/"))))
          (should (equal (drover-session-agent-display opus) "Build"))
          (should (equal (get-text-property 0 'face (drover-session-agent-display opus))
                         (list 'bold (nth 0 opencode-mode-line-agent-faces))))
          (should (equal (get-text-property 0 'face (drover-session-agent-display gpt))
                         (list 'bold (nth 1 opencode-mode-line-agent-faces))))
          ;; Views still group and filter by the agent's identifier.
          (should (equal (drover-session-agent opus) "build"))
          (should (equal (drover-agent-label opus)
                         (concat (propertize "@" 'face (list 'bold (nth 0 opencode-mode-line-agent-faces)))
                                 "Build")))
          (should-not (drover-session-agent-display retired))))
      (drover-opencode-test-with-catalogs nil
        ;; Until the catalogs arrive: the identifiers, the effort chosen.
        (let ((opus (drover-opencode-test-session "ses_1"))
              (gpt (drover-opencode-test-session "ses_2")))
          (should (equal (drover-session-model opus) "claude-opus-5-5"))
          (should (equal (drover-session-effort opus) "max"))
          (should-not (drover-session-provider opus))
          (should (equal (drover-session-provider-name opus) "anthropic"))
          (should (eql (drover-session-context-tokens opus) 190000))
          (should-not (drover-session-context-limit opus))
          (should-not (drover-session-effort gpt))
          ;; The agent by its identifier, plain.
          (should (equal-including-properties (drover-session-agent-display opus) "build")))))))

(ert-deftest drover-opencode-test-catalog-changes-redraw ()
  "A catalog arriving or forgotten is a change: what sessions run reads otherwise."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (should (memq #'drover-opencode--catalog-changed opencode-catalog-changed-functions))
    (let ((changes nil))
      (cl-letf (((symbol-function 'drover-backend-changed)
                 (lambda (&rest arguments) (push arguments changes))))
        (run-hook-with-args 'opencode-catalog-changed-functions 'model "/work/drover/")
        (run-hook-with-args 'opencode-catalog-changed-functions nil nil))
      (should (equal changes '((opencode) (opencode)))))))

(ert-deftest drover-opencode-test-prefetch ()
  "The context of the sessions a view shows is asked of the registry, which fetches it."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1")
                                   (drover-opencode-test-entry "ses_2" :context 5000)
                                   (drover-opencode-test-entry "ses_3"))
    (should (drover-supports-p (drover-opencode-test-session "ses_1") :prefetch))
    (drover-sessions)
    ;; Listing sessions asks nothing.
    (should-not (assq 'opencode-state-context drover-opencode-test-calls))
    (drover-prefetch (list (drover-opencode-test-session "ses_3") (drover-opencode-test-session "ses_1")))
    (should (equal (seq-filter (lambda (call) (eq (car call) 'opencode-state-context))
                               (reverse drover-opencode-test-calls))
                   '((opencode-state-context "ses_3") (opencode-state-context "ses_1"))))))

;;;; Projects

(ert-deftest drover-opencode-test-projects-fetched-on-start ()
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_1")
            (drover-opencode-test-entry "ses_2" :project-id nil :directory "/work/opencode-wt/sub/")
            (drover-opencode-test-entry "ses_3" :project-id "prj_gone" :directory "/work/opencode/")
            (drover-opencode-test-entry "ses_4" :project-id "global" :directory "/tmp/scratch/")
            (drover-opencode-test-entry "ses_5" :project-id nil :directory "/nowhere/"))
    (should-not (drover-session-project (drover-opencode-test-session "ses_1")))
    (drover-start)
    (should (= (length drover-opencode-test-fetches) 1))
    (should-not (drover-session-project (drover-opencode-test-session "ses_1")))
    (drover-opencode-test-answer-projects)
    (should (timerp drover--change-timer))
    (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Drover"))
    ;; A sandbox belongs to its project.
    (should (equal (drover-session-project (drover-opencode-test-session "ses_2")) "opencode"))
    ;; An unknown project ID falls back to the directory.
    (should (equal (drover-session-project (drover-opencode-test-session "ses_3")) "opencode"))
    ;; The root project has no name.
    (should-not (drover-session-project (drover-opencode-test-session "ses_4")))
    (should-not (drover-session-project (drover-opencode-test-session "ses_5")))))

(ert-deftest drover-opencode-test-projects-with-real-lookup ()
  (let ((for-directory (symbol-function 'opencode-project-for-directory))
        (name (symbol-function 'opencode-project-name))
        (root (file-name-as-directory (make-temp-file "drover-opencode" t))))
    (unwind-protect
        (let* ((root (opencode-normalize-directory root))
               (inner (file-name-as-directory (expand-file-name "inner" root)))
               (projects `(((id . "outer") (canonical . ,(directory-file-name root)))
                           ((id . "inner") (name . "Inner") (canonical . ,(directory-file-name inner))))))
          (make-directory inner)
          (drover-opencode-test-with
              (list (drover-opencode-test-entry "ses_1" :project-id nil :directory (expand-file-name "src/" inner))
                    (drover-opencode-test-entry "ses_2" :project-id nil :directory root))
            (cl-letf (((symbol-function 'opencode-project-for-directory) for-directory)
                      ((symbol-function 'opencode-project-name) name))
              (drover-start)
              (drover-opencode-test-answer-projects projects)
              (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Inner"))
              (should (equal (drover-session-project (drover-opencode-test-session "ses_2"))
                             (file-name-nondirectory (directory-file-name root)))))))
      (delete-directory root t))))

(ert-deftest drover-opencode-test-projects-cached ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-opencode-test-answer-projects)
    (dotimes (_ 3)
      (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Drover")))
    (should-not drover-opencode-test-fetches)))

(ert-deftest drover-opencode-test-projects-refreshed-on-update ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-opencode-test-answer-projects)
    (funcall (drover-opencode-test-handler "project.updated")
             '((type . "project.updated") (data (id . "prj_drover") (name . "Renamed"))))
    (should (= (length drover-opencode-test-fetches) 1))
    ;; The previous names stay until the answer.
    (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Drover"))
    (drover-opencode-test-answer-projects '(((id . "prj_drover") (name . "Renamed") (canonical . "/work/drover"))))
    (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Renamed"))))

(ert-deftest drover-opencode-test-projects-taken-from-events ()
  "A project an event sends whole is taken without a request, which would start a process."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (let ((handler (drover-opencode-test-handler "project.updated"))
          (changes 0))
      ;; Starting fetched them.
      (drover-opencode-test-answer-projects)
      (add-hook 'drover-changed-hook (lambda () (cl-incf changes)))
      (funcall handler '((type . "project.updated")
                         (data (id . "prj_drover") (name . "Renamed") (canonical . "/work/drover")
                               (sandboxes) (time (created . 1) (updated . 3) (active . 3)))))
      (should-not drover-opencode-test-fetches)
      (drover-changed-now)
      (should (= changes 1))
      (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Renamed"))
      ;; Only its times changed: nothing to draw again.
      (let ((projects drover-opencode--projects))
        (funcall handler '((type . "project.updated")
                           (data (id . "prj_drover") (name . "Renamed") (canonical . "/work/drover")
                                 (sandboxes) (time (created . 1) (updated . 4) (active . 4)))))
        (should (eq drover-opencode--projects projects)))
      ;; A new project is added.
      (funcall handler '((type . "project.updated")
                         (data (id . "prj_new") (canonical . "/work/new") (sandboxes "/work/new-wt")
                               (time (created . 5) (updated . 5) (active . 5)))))
      (should-not drover-opencode-test-fetches)
      (should (equal (alist-get 'canonical (car (last drover-opencode--projects))) "/work/new"))
      (should (= (length drover-opencode--projects) 4))
      ;; One not whole, or one during a fetch, fetches.
      (funcall handler '((type . "project.updated") (data (id . "prj_drover") (sandboxes . 3))))
      (should (= (length drover-opencode-test-fetches) 1))
      (funcall handler '((type . "project.updated")
                         (data (id . "prj_drover") (name . "Late") (canonical . "/work/drover")
                               (sandboxes))))
      (should (= (length drover-opencode-test-fetches) 1))
      (should drover-opencode--projects-stale))))

(ert-deftest drover-opencode-test-projects-refreshed-on-reconnection ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-opencode-test-answer-projects)
    (funcall (drover-opencode-test-handler "server.connected") '((type . "server.connected")))
    (should (= (length drover-opencode-test-fetches) 1))))

(ert-deftest drover-opencode-test-projects-fetches-coalesce ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (let ((handler (drover-opencode-test-handler "project.updated")))
      (funcall handler nil)
      (funcall handler nil)
      (should (= (length drover-opencode-test-fetches) 1))
      (drover-opencode-test-answer-projects '(((id . "prj_drover") (name . "Stale") (canonical . "/work/drover"))))
      ;; Changes during the fetch fetch once more.
      (should (= (length drover-opencode-test-fetches) 1))
      (drover-opencode-test-answer-projects)
      (should-not drover-opencode-test-fetches)
      (should-not drover-opencode--projects-fetching)
      (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Drover")))))

(ert-deftest drover-opencode-test-projects-failure-keeps-names ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-opencode-test-answer-projects)
    (funcall (drover-opencode-test-handler "project.updated") nil)
    (drover-opencode-test-fail-projects)
    (should-not drover-opencode--projects-fetching)
    (should (equal (drover-session-project (drover-opencode-test-session "ses_1")) "Drover"))
    ;; The next change fetches again.
    (funcall (drover-opencode-test-handler "project.updated") nil)
    (should (= (length drover-opencode-test-fetches) 1))))

(ert-deftest drover-opencode-test-projects-failure-retries-when-stale ()
  (drover-opencode-test-with nil
    (drover-start)
    (funcall (drover-opencode-test-handler "project.updated") nil)
    (drover-opencode-test-fail-projects)
    (should (= (length drover-opencode-test-fetches) 1))
    (drover-opencode-test-fail-projects)
    (should-not drover-opencode-test-fetches)
    (should-not drover-opencode--projects-fetching)))

(ert-deftest drover-opencode-test-projects-signal-resets ()
  (drover-opencode-test-with nil
    (cl-letf (((symbol-function 'opencode-fetch-projects) (lambda (&rest _) (error "No service"))))
      (should-error (drover-opencode--fetch-projects))
      (should-not drover-opencode--projects-fetching))
    (drover-opencode--fetch-projects)
    (should (= (length drover-opencode-test-fetches) 1))))

;;;; Starting and changes

(ert-deftest drover-opencode-test-start ()
  (drover-opencode-test-with nil
    (drover-start)
    (should (memq #'drover-opencode--updated opencode-state-updated-functions))
    (should (equal (mapcar #'car drover-opencode-test-handlers)
                   '("project.updated" "server.connected"
                     "session.archived" "session.unarchived" "session.deleted" "server.connected"
                     ;; A deletion is noted too, for what drover keeps of the conversation.
                     "session.deleted")))
    (should (eq (drover-opencode-test-handler "project.updated") #'drover-opencode--projects-changed))
    (let ((ensure (assq 'opencode-state-ensure drover-opencode-test-calls)))
      (should ensure)
      (should (functionp (cadr ensure)))
      ;; Readiness redraws, even with no session to report.
      (setq drover--change-timer nil)
      (funcall (cadr ensure))
      (should (timerp drover--change-timer)))
    (should (= (length drover-opencode-test-fetches) 1))
    ;; Started once.
    (drover-start)
    (should (= (length drover-opencode-test-fetches) 1))))

(ert-deftest drover-opencode-test-changes-forwarded ()
  (drover-opencode-test-with nil
    (drover-start)
    (let ((changes nil)
          (runs 0))
      (cl-letf (((symbol-function 'drover-backend-changed)
                 (lambda (&rest arguments) (push arguments changes))))
        (run-hook-with-args 'opencode-state-updated-functions "ses_1"))
      (should (equal changes '((opencode "ses_1"))))
      (add-hook 'drover-changed-hook (lambda () (cl-incf runs)))
      (run-hook-with-args 'opencode-state-updated-functions "ses_1")
      (run-hook-with-args 'opencode-state-updated-functions "ses_2")
      (drover-changed-now)
      (should (= runs 1)))))

(ert-deftest drover-opencode-test-buffer-changes-forwarded ()
  "A session buffer opening or closing is a change: lists tell open sessions."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (should (memq #'drover-opencode--updated opencode-session-buffer-functions))
    (let ((changes nil)
          (buffer (generate-new-buffer " *opencode ses_1*")))
      (cl-letf (((symbol-function 'drover-backend-changed)
                 (lambda (&rest arguments) (push arguments changes))))
        ;; opencode.el runs the hook once it registered a new buffer.
        (with-current-buffer buffer
          (opencode-session-mode)
          (setq opencode-session-id "ses_1"))
        (puthash "ses_1" buffer opencode-session-buffers)
        (with-current-buffer buffer
          (run-hook-with-args 'opencode-session-buffer-functions "ses_1"))
        (should (equal changes '((opencode "ses_1"))))
        (should (eq (drover-session-buffer (drover-opencode-test-session "ses_1")) buffer))
        ;; Killed, the buffer unregisters itself, through opencode.el's
        ;; own cleanup.
        (setq changes nil)
        (kill-buffer buffer)
        (should (equal changes '((opencode "ses_1"))))
        (should-not (drover-session-buffer (drover-opencode-test-session "ses_1")))))))

(ert-deftest drover-opencode-test-unload ()
  (drover-test-with-engines
    (drover-opencode--register-engine)
    (drover-opencode-test-with nil
      (drover-start)
      (unwind-protect
          (should-not (drover-opencode-unload-function))
        ;; The tests that follow need what unloading undid.
        (drover-opencode--install))
      (should-not (drover-backends))
      (should-not (drover-engines))
      (should-not drover--model-sources)
      (should-not (memq #'drover-opencode--updated opencode-state-updated-functions))
      (should-not (memq #'drover-opencode--updated opencode-session-buffer-functions))
      (should-not (memq #'drover-opencode--catalog-changed opencode-catalog-changed-functions))
      (should (member '(opencode-events-unregister "project.updated" drover-opencode--projects-changed)
                      drover-opencode-test-calls))
      (should (member '(opencode-events-unregister "server.connected" drover-opencode--projects-changed)
                      drover-opencode-test-calls)))))

;;;; Actions

(ert-deftest drover-opencode-test-open ()
  "A session opens in the window drover selects, or in another one it chooses."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1"))
          (buffer (generate-new-buffer " ses_1")))
      (unwind-protect
          (save-window-excursion
            (delete-other-windows)
            (let ((origin (selected-window)))
              (puthash "ses_1" buffer opencode-session-buffers)
              (drover-open session)
              (should (eq (selected-window) origin))
              (drover-open session t)
              (should-not (eq (selected-window) origin))
              (should (= (length (window-list nil 'nomini)) 2))
              ;; opencode.el shows it in the window selected, whichever.
              (should (equal (reverse drover-opencode-test-calls)
                             '((opencode-session-open-by-id "ses_1" :other-window nil)
                               (opencode-session-open-by-id "ses_1" :other-window nil))))))
        (kill-buffer buffer)))))

(ert-deftest drover-opencode-test-open-fetches-unopened-session ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1"))
          (drover-opencode-test-fetched nil)
          (origin (selected-window)))
      (drover-open session)
      (should (equal drover-opencode-test-calls
                     `((opencode-session-fetch "ses_1" ,(drover-session-directory session)))))
      (funcall drover-opencode-test-fetched '((id . "ses_1")))
      (should (equal (car drover-opencode-test-calls)
                     `(opencode-session-open "ses_1" ,origin :other-window nil))))))

(ert-deftest drover-opencode-test-open-shows-from-the-asking-window ()
  "A session fetched first shows in the window chosen for it, wherever the user went."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (save-window-excursion
      (delete-other-windows)
      (let* ((session (drover-opencode-test-session "ses_1"))
             (drover-opencode-test-fetched nil)
             (origin (selected-window))
             (other (split-window)))
        (drover-open session t)
        (should (eq (selected-window) other))
        ;; The user moved back before the session arrived.
        (select-window origin)
        (funcall drover-opencode-test-fetched '((id . "ses_1")))
        (should (equal (car drover-opencode-test-calls)
                       `(opencode-session-open "ses_1" ,other :other-window nil)))
        (should (eq (selected-window) origin))))))

(ert-deftest drover-opencode-test-buffer ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1"))
          (buffer (generate-new-buffer " ses_1")))
      (should-not (drover-session-buffer session))
      (puthash "ses_1" buffer opencode-session-buffers)
      (should (eq (drover-session-buffer session) buffer))
      (kill-buffer buffer)
      (should-not (drover-session-buffer session)))))

(ert-deftest drover-opencode-test-actions ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1")))
      (drover-respond session)
      (drover-interrupt session)
      (drover-archive session)
      (drover-mark-seen session)
      (should (equal (reverse drover-opencode-test-calls)
                     '((opencode-respond-session "ses_1" nil t)
                       (opencode-session-interrupt "ses_1")
                       (opencode-session-archive "ses_1")
                       (opencode-session-view "ses_1")))))))

(ert-deftest drover-opencode-test-actions-confirm ()
  "Interrupting, marking seen and deleting are confirmed by the service.
Acting on many sessions keeps `drover-bulk-requests' in flight at most,
the next sent as answers come; a refusal is reported, the others done."
  (dolist (property '(:interrupt-confirms :mark-seen-confirms :delete-confirms :archive-confirms))
    (drover-opencode-test-with nil
      (should (drover-backend-property 'opencode property))))
  (pcase-dolist (`(,command ,function ,done)
                 '((drover-interrupt opencode-session-interrupt "Interrupted 20 sessions")
                   (drover-mark-seen opencode-session-view "Marked 20 sessions seen")
                   (drover-delete opencode-session-delete "Deleted 19 sessions")))
    (drover-opencode-test-with (mapcar (lambda (index)
                                         (drover-opencode-test-entry (format "ses_%02d" index) :running t))
                                       (number-sequence 1 20))
      (let ((drover-bulk-requests 5)
            (drover-opencode-test-hold t)
            (sessions (mapcar (lambda (index) (drover-opencode-test-session (format "ses_%02d" index)))
                              (number-sequence 1 20)))
            (messages nil)
            (warnings nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest arguments)
                     (when format-string
                       (push (apply #'format-message format-string arguments) messages))))
                  ((symbol-function 'drover-warn)
                   (lambda (format-string &rest arguments)
                     (push (apply #'format-message format-string arguments) warnings))))
          (funcall command sessions)
          (should (= (length drover-opencode-test-held) 5))
          (let ((most 0)
                (refused (eq function 'opencode-session-delete)))
            (while drover-opencode-test-held
              (setq most (max most (length drover-opencode-test-held)))
              (if refused
                  (progn (drover-opencode-test-answer-held "Session is busy") (setq refused nil))
                (drover-opencode-test-answer-held))
              (accept-process-output nil 0.01))
            (should (= most 5)))
          (should (drover-test-wait-actions 2))
          (should (equal (seq-uniq (mapcar #'car drover-opencode-test-calls)) (list function)))
          (should (= (length drover-opencode-test-calls) 20))
          (let ((report (car (or warnings messages))))
            (should (string-prefix-p done report))
            (when (eq function 'opencode-session-delete)
              (should (string-search "failed for Title ses_01 (POST /api/session/ses_01 failed" report)))))))))

(ert-deftest drover-opencode-test-action-refused-alone ()
  "A refusal of an action on one session is told as a warning."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1" :running t))
    (let ((drover-opencode-test-hold t)
          (warnings nil))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format-string &rest arguments)
                   (push (apply #'format-message format-string arguments) warnings))))
        (drover-interrupt (drover-opencode-test-session "ses_1"))
        (drover-opencode-test-answer-held "Session is busy")
        (should (string-prefix-p "Could not interrupt Title ses_1: POST /api/session/ses_1 failed"
                                 (car warnings)))))))

(ert-deftest drover-opencode-test-pending-prompts ()
  "The pending prompts of a session are counted and withdrawn through opencode.el."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1") (drover-opencode-test-entry "ses_2"))
    (let ((withdrawn nil))
      (cl-letf (((symbol-function 'opencode-pending-prompts)
                 (lambda (id) (if (equal id "ses_1") 2 0)))
                ((symbol-function 'opencode-edit-pending-prompt)
                 (lambda (&rest arguments) (push arguments withdrawn))))
        (should (= (drover-pending-prompts (drover-opencode-test-session "ses_1")) 2))
        (should (= (drover-pending-prompts (drover-opencode-test-session "ses_2")) 0))
        (drover-edit-pending-prompt (drover-opencode-test-session "ses_1"))
        (should (equal withdrawn '((nil "ses_1"))))
        (should-error (drover-edit-pending-prompt (drover-opencode-test-session "ses_2")) :type 'user-error)
        (should (equal withdrawn '((nil "ses_1"))))))))

(ert-deftest drover-opencode-test-withdraw-pending ()
  "Every pending prompt is withdrawn through opencode.el, its text given back rather than edited."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((buffer (generate-new-buffer " ses_1"))
          (opencode-withdrawn-prompt-function #'drover-opencode-edit-withdrawn)
          (drover-opencode--withdrawals (make-hash-table :test #'equal))
          (asked nil)
          (edited nil)
          (texts 'none))
      (unwind-protect
          (cl-letf (((symbol-function 'drover-opencode--buffer) (lambda (_session) buffer))
                    ((symbol-function 'opencode-inbox--shown) (lambda () opencode--inbox))
                    ((symbol-function 'drover-prompt-edit-for) (lambda (_session text) (push text edited)))
                    ((symbol-function 'opencode-edit-pending-prompt)
                     (lambda (id session)
                       (push (list id session) asked)
                       (with-current-buffer buffer
                         (opencode-inbox--set (assoc id opencode--inbox) :withdraw 'asked)
                         ;; The service answers later: the first cancelled, the second delivered.
                         (run-at-time 0.05 nil
                                      (lambda ()
                                        (with-current-buffer buffer
                                          (let ((entry (assoc id opencode--inbox)))
                                            (setq opencode--inbox (delq entry opencode--inbox))
                                            (when (equal id "msg_1")
                                              (funcall opencode-withdrawn-prompt-function "First" buffer))))))))))
            (with-current-buffer buffer
              (setq-local opencode-session-id "ses_1")
              (setq-local opencode--inbox (list (list "msg_1" :text "First" :placed t)
                                                (list "msg_2" :text "Second" :placed t))))
            (let ((session (drover-opencode-test-session "ses_1")))
              (should (drover-supports-p session :withdraw-pending))
              (drover-backend-call session :withdraw-pending (lambda (got) (setq texts got))
                                   (lambda (why) (setq texts why)))
              (with-timeout (5) (while (eq texts 'none) (accept-process-output nil 0.02)))
              (should (equal texts '("First")))
              (should (equal (reverse asked) '(("msg_1" "ses_1") ("msg_2" "ses_1"))))
              ;; Withdrawn for another host, it never reached drover's prompt here.
              (should-not edited)
              (should (zerop (hash-table-count drover-opencode--withdrawals)))
              ;; Nothing pending: nothing withdrawn.
              (setq texts 'none)
              (drover-backend-call session :withdraw-pending (lambda (got) (setq texts got)) #'ignore)
              (should-not texts)
              ;; A function of the user's takes withdrawn prompts: none is withdrawn for another host.
              (let ((opencode-withdrawn-prompt-function #'ignore))
                (should-not (drover-supports-p session :withdraw-pending)))))
        (kill-buffer buffer)))))

(ert-deftest drover-opencode-test-respond-subagent ()
  "Answering a parent asking nothing answers its subagent's oldest request, in place."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_parent" :running t)
            (drover-opencode-test-entry "ses_mid" :parent-id "ses_parent" :running t)
            (drover-opencode-test-entry "ses_deep" :parent-id "ses_mid" :running t
                                        :requests '((:kind question :id "frm_1" :summary "Color?" :time 100.0)))
            (drover-opencode-test-entry "ses_near" :parent-id "ses_parent" :running t
                                        :requests '((:kind permission :id "per_1" :summary "bash" :time 200.0))))
    (should (equal (drover-session-id (drover-session-to-answer (drover-opencode-test-session "ses_parent")))
                   "ses_deep"))
    (drover-respond (drover-opencode-test-session "ses_parent"))
    (drover-respond (drover-opencode-test-session "ses_near"))
    (should (equal (reverse drover-opencode-test-calls)
                   '((opencode-respond-session "ses_deep" nil t)
                     (opencode-respond-session "ses_near" nil t))))))

(ert-deftest drover-opencode-test-preview ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((text nil))
      (drover-preview (drover-opencode-test-session "ses_1") (lambda (reply) (setq text reply)))
      (should (equal text "Last reply of ses_1"))
      (should (equal drover-opencode-test-calls '((opencode-session-last-reply "ses_1")))))))

(ert-deftest drover-opencode-test-recap ()
  "The recap of a session is opencode.el's last turn of it."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((recap nil))
      (drover-recap (drover-opencode-test-session "ses_1") (lambda (value) (setq recap value)))
      (should (equal recap '(:prompt "Prompt of ses_1" :reply "Done" :changes (("a.el" 3 1)))))
      (should (equal drover-opencode-test-calls '((opencode-session-last-turn "ses_1")))))))

(ert-deftest drover-opencode-test-new ()
  (drover-opencode-test-with nil
    (funcall (drover-backend-property 'opencode :new) "/work/drover/")
    (should (equal drover-opencode-test-calls
                   '((opencode-session-create :directory "/work/drover/"))))))

;;;; New operations

(ert-deftest drover-opencode-test-new-operations ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1")))
      (drover-rename session "Renamed")
      (drover-delete session)
      (drover-fork session)
      (drover-compact session)
      (should (equal (reverse drover-opencode-test-calls)
                     '((opencode-rename-session "ses_1" "Renamed")
                       (opencode-session-delete "ses_1")
                       (opencode-session-fork "ses_1")
                       (opencode-session-compact "ses_1")))))))

;;;; Forking in no window

(ert-deftest drover-opencode-test-fork-hidden ()
  "An unshown fork has the service copy the session, and opens the copy in no window."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-opencode-test-with-service
      (let ((session (drover-opencode-test-session "ses_1"))
            (opened nil) (forked nil) (failed nil))
        (cl-letf (((symbol-function 'opencode-session-open)
                   (lambda (info &rest keys) (push (cons info keys) opened)))
                  ((symbol-function 'opencode-request-data) #'identity))
          (should (drover-supports-p session :fork-hidden))
          (drover-backend-call session :fork-hidden
                               (lambda (fork) (push fork forked)) (lambda (message) (push message failed)))
          (pcase-let ((`(post ,path . ,keys) (car requests)))
            (should (equal path "/api/session/ses_1/fork"))
            (should (equal (plist-get keys :directory) "/work/drover/"))
            (should (plist-member keys :buffer))
            (should-not (plist-get keys :buffer))
            ;; Nothing is told before the copy's buffer exists.
            (funcall (plist-get keys :then) '((id . "ses_fork") (title . "Fork of one")))
            (should-not forked)
            (pcase-let ((`(,info . ,open) (car opened)))
              (should (equal (alist-get 'id info) "ses_fork"))
              (should (plist-get open :no-display))
              (with-temp-buffer
                (setq-local opencode-session-id "ses_fork")
                (setq default-directory "/work/drover/")
                (funcall (plist-get open :callback) info))))
          (should (equal (drover-session-key (car forked)) '(opencode . "ses_fork")))
          (should (equal (drover-session-title (car forked)) "Fork of one"))
          (should (equal (drover-session-directory (car forked)) "/work/drover/"))
          (should-not failed)
          ;; A service refusing, and one never answering, say so, once.
          (drover-backend-call session :fork-hidden
                               (lambda (fork) (push fork forked)) (lambda (message) (push message failed)))
          (funcall (plist-get (cddr (car requests)) :else)
                   (opencode-error--make :status 500 :method 'post :path "/api/session/ses_1/fork" :message "Down"))
          (should (string-match-p "Down" (car failed)))
          (should (length= forked 1))
          (let ((drover-opencode-timeout 0.05))
            (drover-backend-call session :fork-hidden
                                 (lambda (fork) (push fork forked)) (lambda (message) (push message failed)))
            (sleep-for 0.2)
            (should (string-match-p "Timed out waiting for the fork" (car failed)))
            ;; Too late, its answer tells nothing more.
            (funcall (plist-get (cddr (car requests)) :else)
                     (opencode-error--make :status 500 :method 'post :path "/api/session/ses_1/fork" :message "Late"))
            (should (length= failed 2))))))))

;;;; Session buffers

(defvar drover-opencode-test-prompt-actions
  '(send clear attach slash mention revert revert-cancel copy-block agent model provider effort directory
         compact fork last-answer open-link schedule)
  "The prompt actions OpenCode session buffers define.")

(ert-deftest drover-opencode-test-session-cache ()
  "A session carries its prompt cache from the registry: expiry, lifetime and tokens."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1") (drover-opencode-test-entry "ses_2"))
    (let ((drover-opencode-test-caches '(("ses_1" :expires 1000.0 :ttl 300.0 :tokens 42
                                          :prompt-tokens 50))))
      (let ((cached (drover-opencode-test-session "ses_1"))
            (bare (drover-opencode-test-session "ses_2")))
        (should (= (drover-session-cache-expires cached) 1000.0))
        (should (= (drover-session-cache-ttl cached) 300.0))
        (should (= (drover-session-cache-tokens cached) 42))
        (should (= (drover-session-cache-prompt-tokens cached) 50))
        (should-not (drover-session-cache-expires bare))
        (should-not (drover-session-cache-ttl bare))
        (should-not (drover-session-cache-tokens bare))
        (should-not (drover-session-cache-prompt-tokens bare))))))

(ert-deftest drover-opencode-test-session-buffer ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (with-temp-buffer
      (opencode-session-mode)
      (should (eq drover-session-at-point-function #'drover-opencode--buffer-session))
      (should (equal (sort (mapcar #'car drover-prompt-actions) #'string<)
                     (sort (copy-sequence drover-opencode-test-prompt-actions) #'string<)))
      (should (eq (alist-get 'send drover-prompt-actions) #'opencode-send-input))
      (should (eq (alist-get 'model drover-prompt-actions) #'drover-opencode--choose-model))
      (should (eq (alist-get 'provider drover-prompt-actions) #'drover-opencode--choose-provider))
      (should (eq (alist-get 'effort drover-prompt-actions) #'opencode-select-variant))
      (dolist (entry drover-prompt-actions)
        (should (symbolp (cdr entry))))
      ;; Before the session is known, there is none.
      (should-not (drover-session-at-point t))
      (setq opencode-session-id "ses_1")
      (should (equal (drover-session-at-point) (drover-opencode-test-session "ses_1")))
      (should-not (drover-session-list-p)))))

(ert-deftest drover-opencode-test-session-buffer-quotes-line ()
  "In a session buffer, the prompt quotes the line at point, never the session."
  (require 'drover-prompt)
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((drover-prompt-buffer-name "*drover opencode quote test*")
          (drover-prompt-require-features nil)
          (org-mode-hook nil)
          (recaps nil))
      (unwind-protect
          (cl-letf (((symbol-function 'drover-prompt--display) #'ignore)
                    ((symbol-function 'drover-prompt--fetch-defaults) #'ignore)
                    ((symbol-function 'drover-prompt--schedule-refresh) #'ignore)
                    ((symbol-function 'drover-recap)
                     (lambda (session _callback) (push (drover-session-id session) recaps))))
            (with-temp-buffer
              (opencode-session-mode)
              (setq opencode-session-id "ses_1")
              (let ((inhibit-read-only t))
                (insert "An answer of the agent, quoted whole\n"))
              (goto-char 4)
              (should (drover-session-at-point))
              (drover-prompt-dwim)
              (should (string-match-p "\n#\\+begin_src markdown\nAn answer of the agent, quoted whole\n#\\+end_src\n"
                                      (with-current-buffer drover-prompt-buffer-name (buffer-string))))
              (should-not recaps)))
        (when-let* ((buffer (get-buffer drover-prompt-buffer-name)))
          (kill-buffer buffer))))))

(ert-deftest drover-opencode-test-session-buffer-quotes-sent-prompt ()
  "A sent prompt's line is quoted whole, its \"> \" too, from anywhere on it.
opencode.el writes the prompt as Comint output, a field of its own,
and the input after it, which `line-beginning-position' and
`line-end-position' stop at: from the start of the line, the quote
held \">\" alone.  The transcript is written by opencode.el's own
rendering of a prompt and of output."
  (require 'drover-prompt)
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((drover-prompt-buffer-name "*drover opencode quote test*")
          (drover-prompt-require-features nil)
          (org-mode-hook nil)
          (prompt "Please investigate: https://example.slack.com/archives/C1/p2"))
      (unwind-protect
          (cl-letf (((symbol-function 'drover-prompt--display) #'ignore)
                    ((symbol-function 'drover-prompt--fetch-defaults) #'ignore)
                    ((symbol-function 'drover-prompt--schedule-refresh) #'ignore))
            (with-temp-buffer
              (opencode-session-mode)
              (setq opencode-session-id "ses_1")
              (let ((process (opencode--make-process (current-buffer)))
                    (name (buffer-name)))
                (unwind-protect
                    (progn
                      (opencode--render-user-prompt prompt)
                      (opencode-output "An answer of the agent\n")
                      (goto-char (point-min))
                      (should (looking-at-p (regexp-quote (concat "> " prompt "\n"))))
                      (should (eq (get-text-property 1 'field) 'output))
                      (should-not (get-text-property 3 'field))
                      (dolist (position (list 1 2 3 20 (pos-eol)))
                        (goto-char position)
                        (drover-prompt-dwim)
                        (with-current-buffer drover-prompt-buffer-name
                          (should (equal (cons position (buffer-string))
                                         (cons position
                                               (format "From buffer %s line 1:\n#+begin_src markdown\n> %s\n#+end_src\n\n"
                                                       name prompt))))
                          (erase-buffer))))
                  (delete-process process)))))
        (when-let* ((buffer (get-buffer drover-prompt-buffer-name)))
          (kill-buffer buffer))))))

(ert-deftest drover-opencode-test-session-buffer-outside-registry ()
  "A session the registry does not hold is described by its buffer."
  (drover-opencode-test-with nil
    (with-temp-buffer
      (opencode-session-mode)
      (setq opencode-session-id "ses_old"
            opencode-session-info '((id . "ses_old") (title . "Old one") (parentID . "ses_0"))
            default-directory "/work/drover/")
      (let ((session (drover-session-at-point)))
        (should (eq (drover-session-backend session) 'opencode))
        (should (equal (drover-session-id session) "ses_old"))
        (should (equal (drover-session-engine-key session) '(opencode . "ses_old")))
        (should (equal (drover-session-title session) "Old one"))
        (should (equal (drover-session-directory session) "/work/drover/"))
        (should (equal (drover-session-parent session) "ses_0"))
        (should (eq (drover-session-status session) 'idle))
        (drover-rename session "New")
        (should (equal (car drover-opencode-test-calls) '(opencode-rename-session "ses_old" "New")))))))

(ert-deftest drover-opencode-test-prompt-actions-run ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (with-temp-buffer
      (opencode-session-mode)
      (setq opencode-session-id "ses_1")
      (let ((ran nil))
        (cl-letf (((symbol-function 'opencode-revert-to-point) (lambda () (interactive) (push 'revert ran)))
                  ((symbol-function 'drover-opencode--choose-model) (lambda () (interactive) (push 'model ran)))
                  ((symbol-function 'drover-opencode--choose-provider) (lambda () (interactive) (push 'provider ran)))
                  ;; It reads the directory of the session's host, another host's included.
                  ((symbol-function 'opencode-session-move) (lambda () (interactive) (push 'move ran)))
                  ((symbol-function 'cd) (lambda (&rest _) (interactive) (ert-fail "Moved with cd"))))
          (call-interactively #'drover-prompt-revert)
          (call-interactively #'drover-prompt-model)
          (call-interactively #'drover-prompt-provider)
          (call-interactively #'drover-prompt-directory))
        (should (equal ran '(move provider model revert))))
      ;; Compacting goes through the service function.
      (call-interactively #'drover-compact)
      (should (equal (car drover-opencode-test-calls) '(opencode-session-compact "ses_1"))))))

(ert-deftest drover-opencode-test-session-model-and-provider-picker ()
  "Local and relayed session actions group six offerings into three editions.
The provider action stays on that session, preserving a supported effort
in the destination's native name, without touching drover's prompt."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (dolist (service '(nil remote-fixture))
      (with-temp-buffer
        (opencode-session-mode)
        (setq opencode-session-id "ses_1"
              opencode-session-model '((id . "gpt-6-astra") (providerID . "github-copilot") (variant . "high")))
        (setq-local opencode--buffer-service service)
        (let* ((providers '(((id . "openai") (name . "OpenAI"))
                            ((id . "github-copilot") (name . "Copilot"))
                            ((id . "gateway") (name . "Gateway"))
                            ((id . "other") (name . "Other"))))
               (models (mapcar
                        (pcase-lambda (`(,provider ,id ,name ,variant))
                          `((providerID . ,provider) (id . ,id) (name . ,name)
                            (variants . (((id . ,variant) (body . ((reasoning_effort . "high"))))))))
                        '(("openai" "gpt-6-astra" "GPT-6 Astra" "high")
                          ("openai" "gpt-6-astra-fast" "GPT-6 Astra Fast" "high")
                          ("openai" "gpt-6-astra-ultrafast" "GPT-6 Astra Ultrafast" "high")
                          ("github-copilot" "gpt-6-astra" "GPT-6 Astra" "high")
                          ("gateway" "gpt-6-astra" "GPT 6 Astra" "deep")
                          ("other" "gpt-6-astra" "GPT-6 Astra" "high"))))
               (choice "GPT-6 Astra") offered switched)
          (cl-letf (((symbol-function 'opencode-catalog-wait)
                     (lambda (kind &optional _directory)
                       (should (eq opencode--buffer-service service))
                       (pcase kind ('model models) ('provider providers) (_ (ert-fail "Wrong catalog")))))
                    ((symbol-function 'drover-opencode--call-local)
                     (lambda (&rest _) (ert-fail "Session picker used the local service")))
                    ((symbol-function 'opencode-switch-model)
                     (lambda (ref &rest _)
                       (should (eq opencode--buffer-service service))
                       (push ref switched)
                       (setq opencode-session-model ref)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt table &rest args)
                       (setq offered (all-completions "" table))
                       (should (member (nth 4 args) offered))
                       (if (eq choice 'quit) (signal 'quit nil)
                         (should (member choice offered))
                         choice))))
            (call-interactively #'drover-prompt-model)
            (should (equal offered '("GPT-6 Astra" "GPT-6 Astra Fast" "GPT-6 Astra Ultrafast")))
            (should (equal (alist-get 'providerID (car switched)) "github-copilot"))
            (setq choice "Gateway")
            (call-interactively #'drover-prompt-provider)
            (should (equal offered '("OpenAI" "Copilot" "Gateway" "Other")))
            (should (equal (car switched) '((id . "gpt-6-astra") (providerID . "gateway") (variant . "deep"))))
            (setq choice "GPT-6 Astra Fast")
            (call-interactively #'drover-prompt-model)
            (should (equal (car switched)
                           '((id . "gpt-6-astra-fast") (providerID . "openai") (variant . "high"))))
            (setq choice "OpenAI")
            (call-interactively #'drover-prompt-provider)
            (should (equal offered '("OpenAI")))
            (setq choice "GPT-6 Astra Ultrafast")
            (call-interactively #'drover-prompt-model)
            (should (equal (alist-get 'id (car switched)) "gpt-6-astra-ultrafast"))
            (setq choice 'quit)
            (let ((before switched))
              (should (eq (condition-case nil (call-interactively #'drover-prompt-model) (quit 'quit)) 'quit))
              (should (eq before switched)))
            (should-not drover-prompt-picked-model)
            (should-not drover-prompt-picked-provider)))))))

(ert-deftest drover-opencode-test-claude-picker-native-catalog ()
  "The recorded mixed catalog shows one Opus, switching each provider by its ID."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (dolist (service '(nil remote-fixture))
      (with-temp-buffer
        (opencode-session-mode)
        (setq opencode-session-id "ses_1"
              opencode-session-model '((id . "claude-opus-5.5") (providerID . "github-copilot") (variant . "high")))
        (setq-local opencode--buffer-service service)
        (let ((choice "Claude Opus 5.5") offered)
          (cl-letf (((symbol-function 'opencode-catalog-wait)
                     (lambda (kind &optional _directory)
                       (should (eq opencode--buffer-service service))
                       (pcase kind ('model drover-opencode-fixtures-models)
                              ('provider drover-opencode-fixtures-providers))))
                    ((symbol-function 'drover-opencode--call-local)
                     (lambda (&rest _) (ert-fail "Session picker used the local service")))
                    ((symbol-function 'opencode-switch-model)
                     (lambda (ref &rest _)
                       (should (eq opencode--buffer-service service))
                       (setq opencode-session-model ref)))
                    ((symbol-function 'completing-read)
                     (lambda (_prompt table &rest args)
                       (setq offered (all-completions "" table))
                       (should (member (nth 4 args) offered))
                       (should (member choice offered))
                       choice)))
            (call-interactively #'drover-prompt-model)
            (should (equal (seq-filter (lambda (label) (string-match-p "Opus 5\\.5" label)) offered)
                           '("Claude Opus 5.5")))
            (should (equal (alist-get 'id opencode-session-model) "claude-opus-5.5"))
            (dolist (provider '("anthropic" "amazon-bedrock" "github-copilot"))
              (setq choice (alist-get 'name (seq-find (lambda (entry) (equal (alist-get 'id entry) provider))
                                                      drover-opencode-fixtures-providers)))
              (call-interactively #'drover-prompt-provider)
              (should (= (length offered) 3))
              (should (equal opencode-session-model
                             `((id . ,(if (equal provider "github-copilot") "claude-opus-5.5" "claude-opus-5-5"))
                               (providerID . ,provider) (variant . "high")))))))))))

(ert-deftest drover-opencode-test-directory-action ()
  "Moving a session of this host reads one of its directories, and asks the service.
The buffer's directory changes only once the service tells the move."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((target (file-name-as-directory (make-temp-file "drover-cd" t)))
          (requests nil))
      (unwind-protect
          (with-temp-buffer
            (opencode-session-mode)
            (setq opencode-session-id "ses_1")
            (let ((before default-directory))
              (drover-opencode--setup-session-buffer)
              (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) target))
                        ((symbol-function 'opencode-request)
                         (lambda (method path &rest arguments)
                           (push (list method path (plist-get arguments :body)) requests))))
                (call-interactively #'drover-prompt-directory))
              (should (equal requests `((post "/api/session/ses_1/move"
                                              ((directory . ,(opencode-directory-name target)))))))
              (should (equal default-directory before))))
        (delete-directory target t)))))

(ert-deftest drover-opencode-test-teardown-keeps-other-actions ()
  (drover-opencode-test-with nil
    (with-temp-buffer
      (opencode-session-mode)
      (drover-prompt-define 'schedule #'ignore)
      (drover-prompt-define 'send #'ignore)
      (drover-opencode--teardown-session-buffer)
      ;; Actions others defined stay, even over the backend's.
      (should (equal drover-prompt-actions '((send . ignore) (schedule . ignore))))
      (should-not drover-session-at-point-function))))

;;;; Clearing the prompt

(ert-deftest drover-opencode-test-clear-input ()
  "Clearing erases what follows the process mark, undoably."
  (drover-opencode-test-with nil
    (let* ((buffer (generate-new-buffer "*drover-opencode-test-clear*"))
           (process nil))
      (unwind-protect
          (with-current-buffer buffer
            (opencode-session-mode)
            (setq process (make-pipe-process :name "drover-test-prompt" :buffer buffer :noquery t))
            (let ((inhibit-read-only t))
              (insert "Earlier answer\n"))
            (set-marker (process-mark process) (point))
            (insert "A prompt being written")
            (buffer-enable-undo)
            (undo-boundary)
            (should (eq (alist-get 'clear drover-prompt-actions) #'drover-opencode--clear-input))
            (call-interactively #'drover-prompt-clear)
            (should (equal (buffer-string) "Earlier answer\n"))
            (primitive-undo 1 buffer-undo-list)
            (should (equal (buffer-string) "Earlier answer\nA prompt being written"))
            ;; Nothing written: nothing to erase.
            (delete-region (process-mark process) (point-max))
            (call-interactively #'drover-prompt-clear)
            (should (equal (buffer-string) "Earlier answer\n")))
        (when (process-live-p process)
          (delete-process process))
        (kill-buffer buffer)))
    (with-temp-buffer
      (drover-opencode--setup-session-buffer)
      (should-error (call-interactively #'drover-prompt-clear) :type 'user-error))))

;;;; Older sessions

(defvar drover-opencode-test-history-fetch nil
  "Arguments of the last stubbed `opencode-fetch-sessions', as a plist.")

(defmacro drover-opencode-test-with-history (&rest body)
  "Run BODY with `opencode-fetch-sessions' stubbed, its call recorded."
  (declare (indent 0) (debug t))
  `(let ((drover-opencode-test-history-fetch nil))
     (cl-letf (((symbol-function 'opencode-fetch-sessions)
                (lambda (query callback &optional else)
                  (setq drover-opencode-test-history-fetch
                        (list :query query :callback callback :else else
                              :directory default-directory)))))
       ,@body)))

(ert-deftest drover-opencode-test-history ()
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_live" :running t :title "Live"))
    (drover-opencode-test-with-history
      (drover-start)
      (drover-opencode-test-answer-projects)
      (let* ((received :none)
             ;; As opencode.el names a location: on Windows, absolute, its drive upper case.
             (directory (opencode-normalize-directory "/work/drover/"))
             (drover-opencode-test-branches (cons (cons directory "main") drover-opencode-test-branches)))
        (funcall (drover-backend-property 'opencode :history)
                 (lambda (sessions) (setq received sessions)))
        ;; Every unarchived session of every project.
        (should (equal (plist-get drover-opencode-test-history-fetch :query) '((archived . "false"))))
        (should (equal (plist-get drover-opencode-test-history-fetch :directory) (expand-file-name "~/")))
        (funcall (plist-get drover-opencode-test-history-fetch :callback)
                 '(((id . "ses_old") (title . "An old one") (projectID . "prj_drover")
                    (location (directory . "/work/drover/")) (agent . "build")
                    (model (id . "claude")) (parentID . "ses_parent")
                    (time (created . 1000000) (updated . 2000000) (idle . 2000000) (viewed . 2000000)))
                   ((id . "ses_unseen") (title . "Ended unseen") (outcome . "failed")
                    (location (directory . "/work/opencode/"))
                    (time (created . 3000000) (updated . 4000000) (idle . 4000000) (viewed . 1000)))
                   ((id . "ses_bare"))))
        (should (equal (mapcar #'drover-session-id received) '("ses_old" "ses_unseen" "ses_bare")))
        (let ((old (nth 0 received))
              (unseen (nth 1 received))
              (bare (nth 2 received)))
          (should (eq (drover-session-backend old) 'opencode))
          (should (equal (drover-session-engine-key old) '(opencode . "ses_old")))
          (should (equal (drover-session-title old) "An old one"))
          ;; Spelt as Emacs spells it: on Windows, its drive lower case.
          (should (equal (drover-session-directory old) (file-name-as-directory directory)))
          (when (eq system-type 'windows-nt)
            (should (string-match-p "\\`[a-z]:/" (drover-session-directory old))))
          (should (equal (drover-session-project old) "Drover"))
          (should (equal (drover-session-branch old) "main"))
          (should (equal (drover-session-parent old) "ses_parent"))
          (should (equal (drover-session-agent old) "build"))
          (should (equal (drover-session-model old) (concat "claude in " directory)))
          ;; The registry has no context size of a session it does not hold.
          (should-not (drover-session-context-tokens old))
          (should (eql (drover-session-created old) 1000.0))
          (should (eql (drover-session-updated old) 2000.0))
          ;; Statuses are what the service tells: seen is idle.
          (should (eq (drover-session-status old) 'idle))
          (should (eq (drover-session-status unseen) 'failed))
          (should (eql (drover-session-since unseen) 4000.0))
          (should (equal (drover-session-project unseen) "opencode"))
          (should (eq (drover-session-status bare) 'idle))
          (should-not (drover-session-directory bare)))))))

(ert-deftest drover-opencode-test-history-in-lists ()
  "Older sessions join the live ones, which win."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_live" :running t :title "Live"))
    (drover-opencode-test-with-history
      (let ((drover-show-history nil)
            (drover--history nil))
        (drover-set-show-history t)
        (funcall (plist-get drover-opencode-test-history-fetch :callback)
                 '(((id . "ses_live") (title . "Stale"))
                   ((id . "ses_old") (title . "Old"))))
        (should (equal (mapcar #'drover-session-title (drover-known-sessions)) '("Live" "Old")))
        (should (equal (drover-session-title (drover-find 'opencode "ses_old")) "Old"))
        (drover-set-show-history nil)))))

(ert-deftest drover-opencode-test-history-failure ()
  (drover-opencode-test-with nil
    (drover-opencode-test-with-history
      (let ((called nil)
            (messages nil))
        (funcall (drover-backend-property 'opencode :history) (lambda (_) (setq called t)))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest arguments) (push (apply #'format format arguments) messages))))
          (funcall (plist-get drover-opencode-test-history-fetch :else)
                   (opencode-error--make :status 500 :method 'get :path "/api/session" :message "Down")))
        (should-not called)
        (should (string-match-p "older OpenCode sessions.*Down" (car messages)))))))

(ert-deftest drover-opencode-test-archived ()
  "Archived sessions come from the service on demand, telling when; one is restored."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_live" :running t :title "Live"))
    (drover-opencode-test-with-history
      (drover-set-show-archived t)
      ;; Every archived session of every project, not waited for.
      (should (equal (plist-get drover-opencode-test-history-fetch :query) '((archived . "true"))))
      (should (equal (plist-get drover-opencode-test-history-fetch :directory) (expand-file-name "~/")))
      (should-not (drover-archived-sessions))
      (funcall (plist-get drover-opencode-test-history-fetch :callback)
               '(((id . "ses_gone") (title . "Put away") (location (directory . "/work/drover/"))
                  (time (created . 1000000) (updated . 2000000) (archived . 3000000)))))
      (let ((gone (drover-find 'opencode "ses_gone")))
        (should (eql (drover-session-archived gone) 3000.0))
        (should (drover-session-archived-p gone))
        (should (drover-unarchivable-p gone))
        (should-not (drover-archivable-p gone))
        ;; Listed with the live sessions, never among them.
        (should (equal (mapcar #'drover-session-id (drover-known-sessions)) '("ses_live" "ses_gone")))
        (should (equal (mapcar #'drover-session-id (drover-sessions)) '("ses_live")))
        (should (equal (mapcar #'car (drover-group-trees (drover-view-trees) 'status))
                       '(working archived)))
        ;; z restores it on the service.
        (drover-unarchive gone)
        (should (equal (assq 'opencode-session-archive drover-opencode-test-calls)
                       '(opencode-session-archive "ses_gone" t))))
      ;; z archives a live one there, not in drover's archive.
      (drover-archive (drover-find 'opencode "ses_live"))
      (should (equal (assq 'opencode-session-archive drover-opencode-test-calls)
                     '(opencode-session-archive "ses_live")))
      (drover-set-show-archived nil)
      (should-not drover--archived))))

(defmacro drover-opencode-test-with-buffers (inputs &rest body)
  "Run BODY with session buffers of ses_1, ses_2... holding INPUTS unsent.
`buffers' is bound to them, in that order; each refuses to be killed
by asking, and is killed after BODY if it is still live."
  (declare (indent 1) (debug t))
  `(let ((buffers (seq-map-indexed (lambda (_input index)
                                     (generate-new-buffer (format "*drover-opencode-test-ses_%d*" (1+ index))))
                                   ,inputs)))
     (unwind-protect
         (progn
           (seq-map-indexed
            (lambda (input index)
              (let ((buffer (nth index buffers))
                    (id (format "ses_%d" (1+ index))))
                (with-current-buffer buffer
                  (opencode-session-mode)
                  (setq-local opencode-session-id id)
                  (let ((process (make-pipe-process :name "drover-test-archive" :buffer buffer
                                                    :noquery t)))
                    (let ((inhibit-read-only t))
                      (insert "An answer\n"))
                    (set-marker (process-mark process) (point))
                    (insert input))
                  (add-hook 'kill-buffer-query-functions (lambda () (error "Asked")) nil t))
                (puthash id buffer opencode-session-buffers)))
            ,inputs)
           ,@body)
       (dolist (buffer buffers)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (let ((kill-buffer-query-functions nil))
               (kill-buffer buffer))))))))

(ert-deftest drover-opencode-test-handed-back ()
  "A turn opencode.el hands back from a session buffer hands the session its turn.
An answer to a subagent's request brings its parent's buffer, the one
the user looks at; an answer another host gives here does not count."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1")
                                   (drover-opencode-test-entry "ses_2" :parent-id "ses_1"))
    (drover-start)
    (should (memq #'drover-opencode--handed-back opencode-handed-back-functions))
    (drover-opencode-test-with-buffers '("" "")
      (let ((noted nil))
        (cl-letf (((symbol-function 'drover-note-handed-off)
                   (lambda (session how origin &optional buffer)
                     (push (list (drover-session-id session) how origin (and buffer (buffer-name buffer)))
                           noted))))
          (save-window-excursion
            (set-window-buffer (selected-window) (nth 0 buffers))
            (with-current-buffer (nth 0 buffers)
              (opencode-handed-back 'command))
            (with-current-buffer (nth 1 buffers)
              (opencode-handed-back 'question)
              (let ((drover-opencode--answering t))
                (opencode-handed-back 'permission)))
            (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
            (with-current-buffer (nth 1 buffers)
              (opencode-handed-back 'permission))))
        (should (equal (reverse noted)
                       `(("ses_1" prompt front-end nil)
                         ("ses_2" answer front-end ,(buffer-name (nth 0 buffers)))
                         ("ses_2" answer front-end nil))))
        ;; In a buffer of another host's service, the session the remote
        ;; layer tells it shows; for an answer from another buffer, that one's.
        (setq noted nil)
        (cl-letf (((symbol-function 'drover-note-handed-off)
                   (lambda (session how origin &optional buffer)
                     (push (list (drover-session-id session) how origin (and buffer (buffer-name buffer)))
                           noted)))
                  ((symbol-function 'drover-opencode--remote-p) (lambda () t)))
          (save-window-excursion
            (with-current-buffer (nth 0 buffers)
              (setq-local drover-session-at-point-function
                          (lambda () (drover-session-create :backend 'remote:core :id '(opencode . "ses_r")))))
            (set-window-buffer (selected-window) (nth 0 buffers))
            (with-current-buffer (nth 0 buffers)
              (opencode-handed-back 'prompt))
            (with-current-buffer (nth 1 buffers)
              (setq-local drover-session-at-point-function nil)
              (opencode-handed-back 'question))))
        (should (equal (reverse noted)
                       `(((opencode . "ses_r") prompt front-end nil)
                         ((opencode . "ses_r") answer front-end ,(buffer-name (nth 0 buffers))))))))))

(ert-deftest drover-opencode-test-input-sent ()
  "Input the user sends from a session buffer is told with its text and start."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (should (memq #'drover-opencode--input-sent opencode-input-sent-functions))
    (drover-opencode-test-with-buffers '("")
      (let ((noted nil))
        (cl-letf (((symbol-function 'drover-note-sent-text)
                   (lambda (session text &optional buffer start)
                     (push (list (drover-session-id session) text (eq buffer (nth 0 buffers)) start) noted))))
          (with-current-buffer (nth 0 buffers)
            (run-hook-with-args 'opencode-input-sent-functions 'prompt "see thread" 12)))
        (should (equal noted '(("ses_1" "see thread" t 12))))))))

(ert-deftest drover-opencode-test-archive-closes-buffer ()
  "Archiving closes the session's buffer once the service took it, mid-turn too.
It asks nothing, and keeps the input typed; the report tells the buffer
closes then, and the close tells only of the input kept."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1" :running t)
                                   (drover-opencode-test-entry "ses_2"))
    (drover-opencode-test-with-buffers '("A follow-up half typed" "")
      (let ((kill-ring nil)
            (interprogram-cut-function nil)
            (messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest arguments)
                     (push (apply #'format-message format arguments) messages))))
          (should (eq (drover-session-status (drover-opencode-test-session "ses_1")) 'working))
          (drover-archive (drover-opencode-test-session "ses_1"))
          (drover-archive (drover-opencode-test-session "ses_2"))
          (should (equal (seq-filter (lambda (call) (eq (car call) 'opencode-session-archive))
                                     drover-opencode-test-calls)
                         '((opencode-session-archive "ses_2") (opencode-session-archive "ses_1"))))
          ;; Not before the service answered.
          (should (seq-every-p #'buffer-live-p buffers))
          (should (equal messages
                         '("Archived Title ses_2" "Archived Title ses_1")))
          (setq messages nil)
          (drover-opencode-test-answer-archive "ses_2")
          (should-not (buffer-live-p (nth 1 buffers)))
          (should (buffer-live-p (nth 0 buffers)))
          (should-not messages)
          (drover-opencode-test-answer-archive "ses_1")
          (should-not (seq-some #'buffer-live-p buffers))
          (should (zerop (hash-table-count opencode-session-buffers)))
          (should (equal kill-ring '("A follow-up half typed")))
          (should (equal messages '("Archived Title ses_1; its unsent input is in the kill ring")))
          (should-not drover--closing)
          (should-not drover--confirming))))))

(ert-deftest drover-opencode-test-archive-refused-keeps-buffer ()
  "A refused archive leaves the buffer open, its input in place, and says why on one line."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-opencode-test-with-buffers '("Not sent yet")
      (let ((kill-ring nil)
            (warnings nil))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (type message &rest _) (push (list type message) warnings))))
          (drover-archive (drover-opencode-test-session "ses_1"))
          (drover-opencode-test-answer-archive "ses_1" (concat "Session is busy\n" (make-string 500000 ?x)))
          (should (buffer-live-p (car buffers)))
          (should (equal (with-current-buffer (car buffers)
                           (buffer-substring-no-properties
                            (process-mark (get-buffer-process (current-buffer))) (point-max)))
                         "Not sent yet"))
          (should-not kill-ring)
          (should (= (length warnings) 1))
          (pcase-let ((`(,type ,message) (car warnings)))
            (should (eq type 'drover))
            (should (string-prefix-p "Could not archive Title ses_1: PATCH /api/session/ses_1 failed" message))
            (should (string-suffix-p "; its buffer stays open" message))
            (should-not (string-search "\n" message))
            (should (< (length message) 400)))
          (should-not drover--confirming))))))

(ert-deftest drover-opencode-test-archive-restored-before-confirmed ()
  "A session restored before its archive was confirmed keeps its buffer."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-opencode-test-with-buffers '("")
      (let ((warnings nil))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (type message &rest _) (push (list type message) warnings))))
          (drover-archive (drover-opencode-test-session "ses_1"))
          (drover-unarchive (drover-opencode--session
                             (append '(:archived 1.0) (opencode-state-get "ses_1"))))
          (drover-opencode-test-answer-archive "ses_1")
          (drover-opencode-test-answer-archive "ses_1")
          (should (buffer-live-p (car buffers)))
          (should-not warnings)
          ;; Archived again, then killed by the user before the answer:
          ;; nothing to close, nothing told.
          (drover-archive (drover-opencode-test-session "ses_1"))
          (with-current-buffer (car buffers)
            (let ((kill-buffer-query-functions nil))
              (kill-buffer)))
          (drover-opencode-test-answer-archive "ses_1")
          (should-not warnings)
          (should-not drover--confirming))))))

(ert-deftest drover-opencode-test-archived-buffer-session ()
  "The buffer of a session the registry knows archived tells it is."
  (drover-opencode-test-with nil
    (cl-letf (((symbol-function 'opencode-state-get)
               (lambda (id) (and (equal id "ses_put") (list :id id :archived 3000.0)))))
      (should (eql (drover-session-archived (drover-opencode--session-of "ses_put" "Put away")) 3000.0))
      (should (drover-unarchivable-p (drover-opencode--session-of "ses_put")))
      (should-not (drover-session-archived (drover-opencode--session-of "ses_other"))))))

(ert-deftest drover-opencode-test-archived-failure ()
  (drover-opencode-test-with nil
    (drover-opencode-test-with-history
      (let ((called nil)
            (messages nil))
        (funcall (drover-backend-property 'opencode :archived) (lambda (_) (setq called t)))
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest arguments) (push (apply #'format format arguments) messages))))
          (funcall (plist-get drover-opencode-test-history-fetch :else)
                   (opencode-error--make :status 500 :method 'get :path "/api/session" :message "Down")))
        (should-not called)
        (should (string-match-p "archived OpenCode sessions.*Down" (car messages)))))))

(ert-deftest drover-opencode-test-deleted-noted ()
  "A session the service deleted, whatever asked it to, is noted deleted: what drover keeps of it goes."
  (drover-opencode-test-with nil
    (drover-start)
    (let* ((deleted nil)
           (drover-conversation-deleted-functions (list (lambda (key) (push key deleted)))))
      (should (memq #'drover-opencode--session-deleted
                    (mapcar #'cdr (seq-filter (lambda (entry) (equal (car entry) "session.deleted"))
                                              drover-opencode-test-handlers))))
      (drover-opencode--session-deleted '((type . "session.deleted") (data (sessionID . "ses_gone"))))
      (should (equal deleted '((opencode . "ses_gone"))))
      ;; An event naming no session tells nothing; nor does one of another host's service.
      (drover-opencode--session-deleted '((type . "session.deleted") (data)))
      (cl-letf (((symbol-function 'drover-opencode--remote-p) (lambda () t)))
        (drover-opencode--session-deleted '((type . "session.deleted") (data (sessionID . "ses_there")))))
      (should (equal deleted '((opencode . "ses_gone")))))))

(ert-deftest drover-opencode-test-prompts-told ()
  "The service tells the user's prompts, whichever client sent them; drover's own are left out.
And the prompts the event stream missed are read from the service."
  (drover-opencode-test-with nil
    (drover-start)
    (let* ((told nil)
           (drover-user-prompt-functions (list (lambda (&rest arguments) (push arguments told) nil)))
           (event (lambda (type text &optional metadata)
                    `((type . "session.inbox.enqueued") (created . 1795000000000)
                      (data (sessionID . "ses_a") (inboxID . "msg_1")
                            (item (type . ,type) (payload (text . ,text) ,@(and metadata `((metadata . ,metadata))))
                                  (delivery . "steer")))))))
      (should (memq #'drover-opencode--prompt-enqueued (gethash "session.inbox.enqueued" opencode-events--handlers)))
      (should (memq #'drover-opencode--prompts-missed (gethash "server.connected" opencode-events--handlers)))
      (should (drover-backend-property 'opencode :prompts-told))
      ;; Typed in the TUI, the web app, a buffer: told by the service, with its identifier.
      (drover-opencode--prompt-enqueued (funcall event "user" "send #1" '((thinkingLoss . "ask"))))
      (should (equal told '(((opencode . "ses_a") "send #1" 1795000000.0 "msg_1"))))
      ;; Submitted by drover, for an agent, a schedule or another host; or no prompt of a user.
      (drover-opencode--prompt-enqueued (funcall event "user" "send #1" '((drover (submitted . t)))))
      (drover-opencode--prompt-enqueued (funcall event "synthetic" "send #1"))
      (cl-letf (((symbol-function 'drover-opencode--remote-p) (lambda () t)))
        (drover-opencode--prompt-enqueued (funcall event "user" "send #1")))
      (should (length= told 1))
      ;; drover's prompt and the buffers tell nothing more: the service told it.
      (drover-note-sent-text (drover-session-create :backend 'opencode :id "ses_a") "send #1")
      (should (length= told 1))
      ;; What the stream missed, read from the service: the user's prompts since the time asked.
      (drover-opencode-test-with-service
        (let ((read 'none))
          (drover-opencode--user-prompts (drover-session-create :backend 'opencode :id "ses_a" :directory "/work/")
                                         1795000000.0 (lambda (prompts) (setq read prompts)))
          (pcase-let ((`(get ,path . ,keys) (car requests)))
            (should (equal path "/api/session/ses_a/message"))
            (should (equal (plist-get keys :directory) "/work/"))
            (funcall (plist-get keys :then)
                     `((data ((type . "assistant") (id . "msg_4") (time (created . 1795000004000)))
                             ((type . "user") (id . "msg_3") (text . "send #2") (time (created . 1795000003000)))
                             ((type . "user") (id . "msg_2") (text . "send #2") (time (created . 1795000002000))
                              (metadata (drover (submitted . t))))
                             ((type . "user") (id . "msg_0") (text . "earlier") (time (created . 1794999999000)))))))
          (should (equal read '((:id "msg_3" :time 1795000003.0 :text "send #2"))))
          ;; A service not answering tells nothing.
          (drover-opencode--user-prompts (drover-session-create :backend 'opencode :id "ses_b") 0
                                         (lambda (prompts) (setq read prompts)))
          (funcall (plist-get (cddr (car requests)) :else) 'refused)
          (should-not read))))))

(ert-deftest drover-opencode-test-archived-fetched-again ()
  "Archiving, restoring or deleting a session fetches the lists shown again, once a burst ends."
  (drover-opencode-test-with nil
    (drover-start)
    (let ((fetched nil))
      (cl-letf (((symbol-function 'drover-history-fetch) (lambda (&rest arguments) (push (cons 'history arguments) fetched)))
                ((symbol-function 'drover-archived-fetch) (lambda (&rest arguments) (push (cons 'archived arguments) fetched))))
        (dolist (type '("session.archived" "session.unarchived" "session.deleted" "server.connected"))
          (should (memq #'drover-opencode--sessions-moved
                        (mapcar #'cdr (seq-filter (lambda (entry) (equal (car entry) type))
                                                  drover-opencode-test-handlers)))))
        ;; Nothing shown, nothing fetched.
        (drover-opencode--sessions-moved '((type . "session.archived")))
        (should-not drover-opencode--refetch-timer)
        (let ((drover-show-archived t))
          (drover-opencode--sessions-moved '((type . "session.archived")))
          (let ((first drover-opencode--refetch-timer))
            (should (timerp first))
            (drover-opencode--sessions-moved '((type . "session.unarchived")))
            ;; A burst is fetched once, after the last event.
            (should-not (memq first timer-list))
            (should (timerp drover-opencode--refetch-timer)))
          (cancel-timer drover-opencode--refetch-timer)
          (drover-opencode--refetch)
          (should (equal fetched '((archived opencode))))
          (should-not drover-opencode--refetch-timer)
          (let ((drover-show-history t))
            (setq fetched nil)
            (drover-opencode--refetch)
            (should (equal fetched '((archived opencode) (history opencode))))))))))

;;;; The dispatch menu

(defun drover-opencode-test--archived-infos (&rest ids)
  "Return the infos of archived sessions IDS, as the service lists them."
  (mapcar (lambda (id)
            `((id . ,id) (title . ,(concat "Put away " id)) (location (directory . "/work/drover/"))
              (time (created . 1000000) (updated . 2000000) (archived . 3000000))))
          ids))

(ert-deftest drover-opencode-test-restored-leaves-archived ()
  "A session the registry tells restored, as a prompt sent to it restores it, leaves the archived ones.
The service's event fetches them again later; the registry tells first."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_live"))
    (drover-opencode-test-with-history
      (drover-set-show-archived t)
      (funcall (plist-get drover-opencode-test-history-fetch :callback)
               (drover-opencode-test--archived-infos "ses_a" "ses_b" "ses_c"))
      (cl-letf (((symbol-function 'opencode-state-sessions)
                 ;; As the registry lists them: archived ones left out.
                 (lambda (&optional _)
                   (seq-remove (lambda (entry) (plist-get entry :archived)) drover-opencode-test-entries))))
        (cl-flet ((archived () (sort (mapcar #'drover-session-id (drover-archived-sessions)) #'string<))
                (registry (id archived)
                  (setq drover-opencode-test-entries
                        (append (seq-remove (lambda (entry) (equal (plist-get entry :id) id))
                                            drover-opencode-test-entries)
                                (list (drover-opencode-test-entry id :archived archived))))))
        (should (equal (archived) '("ses_a" "ses_b" "ses_c")))
        ;; A buffer opened on it, the registry holds it, archived still.
        (registry "ses_a" 3000.0)
        (drover-opencode--updated "ses_a")
        (should (equal (archived) '("ses_a" "ses_b" "ses_c")))
        ;; Restored: it leaves the archived sessions, and lists show it live.
        (registry "ses_a" nil)
        (drover-opencode--updated "ses_a")
        (should (memq 'opencode drover--changed-backends))
        (should (equal (archived) '("ses_b" "ses_c")))
        (should (equal (mapcar #'drover-session-id (drover-known-sessions)) '("ses_live" "ses_a" "ses_b" "ses_c")))
        (should-not (drover-session-archived (drover-find 'opencode "ses_a")))
        ;; Several changes told at once.
        (registry "ses_c" nil)
        (drover-opencode--updated nil)
        (should (equal (archived) '("ses_b")))
        ;; A session the registry does not hold tells nothing.
        (drover-opencode--updated "ses_b")
        (should (equal (archived) '("ses_b")))
        ;; Archived sessions hidden, nothing is looked at.
        (registry "ses_b" nil)
        (drover-set-show-archived nil)
        (setq drover--changed-backends nil)
        (drover-opencode--updated "ses_b")
        (should-not (memq 'opencode drover--changed-backends)))))))

(defun drover-opencode-test--as-registry ()
  "Return the entries `opencode-state-sessions' lists, as the registry does.
Archived sessions are left out, unless their buffer is open."
  (seq-remove (lambda (entry)
                (and (plist-get entry :archived)
                     (not (buffer-live-p (gethash (plist-get entry :id) opencode-session-buffers)))))
              drover-opencode-test-entries))

(defun drover-opencode-test--set-entry (id &rest properties)
  "Make the registry entry of ID that of `drover-opencode-test-entry' with PROPERTIES."
  (setq drover-opencode-test-entries
        (mapcar (lambda (entry)
                  (if (equal (plist-get entry :id) id) (apply #'drover-opencode-test-entry id properties) entry))
                drover-opencode-test-entries)))

(ert-deftest drover-opencode-test-archived-parent-takes-subagents ()
  "The subagents of a session archived alone go with it, into the archive.
The service archives a session alone: its subagents, unarchived, stayed
among the sessions in use, at the top of trees of their own.  They go
whether or not a buffer is open, as an archived session does; a parent
the registry does not hold, deleted or not fetched, archives nothing."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_live")
            (drover-opencode-test-entry "ses_root" :archived 5.0)
            (drover-opencode-test-entry "ses_sub" :parent-id "ses_root")
            (drover-opencode-test-entry "ses_deep" :parent-id "ses_sub")
            (drover-opencode-test-entry "ses_orphan" :parent-id "ses_deleted")
            (drover-opencode-test-entry "ses_open" :archived 6.0)
            (drover-opencode-test-entry "ses_kept" :parent-id "ses_open"))
    (let ((buffer (generate-new-buffer " *drover-opencode-test-open*")))
      (unwind-protect
          (cl-letf (((symbol-function 'opencode-state-sessions)
                     (lambda (&optional _) (drover-opencode-test--as-registry))))
            (puthash "ses_open" buffer opencode-session-buffers)
            (puthash "ses_kept" buffer opencode-session-buffers)
            (drover-index)
            (drover-changed-now)
            (cl-flet ((listed () (sort (mapcar #'drover-session-id (drover-index-sessions)) #'string<)))
              (should (equal (listed) '("ses_live" "ses_orphan")))
              (should (equal (listed) (sort (mapcar #'drover-session-id (drover-sessions)) #'string<)))
              (dolist (id '("ses_sub" "ses_deep" "ses_kept"))
                (should-not (drover-opencode--session-by-id id)))
              (should (drover-opencode--session-by-id "ses_orphan"))
              ;; Restored, its subagents come back with it, told one by one.
              (drover-opencode-test--set-entry "ses_root")
              (drover-opencode--updated "ses_root")
              (drover-changed-now)
              (should (equal (listed) '("ses_deep" "ses_live" "ses_orphan" "ses_root" "ses_sub")))
              (should (equal (drover-index-parent '(opencode . "ses_sub")) '(opencode . "ses_root")))
              ;; Archived again, they leave with it.
              (drover-opencode-test--set-entry "ses_root" :archived 7.0)
              (drover-opencode--updated "ses_root")
              (drover-changed-now)
              (should (equal (listed) '("ses_live" "ses_orphan")))
              ;; Deleted, it leaves them at the top of trees of their own.
              (setq drover-opencode-test-entries
                    (seq-remove (lambda (entry) (equal (plist-get entry :id) "ses_root"))
                                drover-opencode-test-entries))
              (drover-opencode--updated "ses_root")
              (drover-changed-now)
              (should (equal (listed) '("ses_deep" "ses_live" "ses_orphan" "ses_sub")))
              (should-not (drover-index-parent '(opencode . "ses_sub")))
              (should (equal (listed) (sort (mapcar #'drover-session-id (drover-sessions)) #'string<)))))
        (kill-buffer buffer)))))

(ert-deftest drover-opencode-test-archived-subagents-in-archive ()
  "The subagents of an archived session show with it, among the archived ones, never older.
Lists show them under it, in the archived group."
  (drover-opencode-test-with
      (list (drover-opencode-test-entry "ses_live")
            (drover-opencode-test-entry "ses_root" :archived 3000.0)
            (drover-opencode-test-entry "ses_sub" :parent-id "ses_root"))
    (drover-opencode-test-with-history
      (cl-letf (((symbol-function 'opencode-state-sessions)
                 (lambda (&optional _) (drover-opencode-test--as-registry))))
        (let ((drover-show-subagents 'all))
          (drover-set-show-archived t)
          (funcall (plist-get drover-opencode-test-history-fetch :callback)
                   (drover-opencode-test--archived-infos "ses_root"))
          (should (equal (mapcar #'drover-session-id (drover-archived-sessions)) '("ses_root" "ses_sub")))
          ;; Archived with it, dimmed as it is, and restored with it, not alone.
          (let ((sub (seq-find (lambda (session) (equal (drover-session-id session) "ses_sub"))
                               (drover-archived-sessions))))
            (should (eql (drover-session-archived sub) 3000.0))
            (should-not (drover-unarchivable-p sub))
            (should-not (drover-archivable-p sub)))
          (should (equal (mapcar #'drover-session-id (drover-known-sessions)) '("ses_live" "ses_root" "ses_sub")))
          (should (equal (mapcar (lambda (group) (cons (car group) (drover-test-tree-shape (cdr group))))
                                 (drover-group-trees (drover-view-trees) 'status))
                         '((idle ("ses_live")) (archived ("ses_root" ("ses_sub"))))))
          (drover-set-show-archived nil)
          (drover-set-show-history t)
          (funcall (plist-get drover-opencode-test-history-fetch :callback)
                   '(((id . "ses_sub") (parentID . "ses_root")) ((id . "ses_old"))))
          (should (equal (mapcar #'drover-session-id (drover-known-sessions)) '("ses_live" "ses_old")))
          (drover-set-show-history nil))))))

(ert-deftest drover-opencode-test-unarchive-confirmed ()
  "Restoring an archived session drops it from the archived ones once the service took it.
A refusal is told on one line, as a warning, the session staying archived."
  (drover-opencode-test-with nil
    (drover-opencode-test-with-history
      (drover-set-show-archived t)
      (funcall (plist-get drover-opencode-test-history-fetch :callback)
               (drover-opencode-test--archived-infos "ses_a" "ses_b"))
      (let ((warnings nil))
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (_type message &rest _) (push message warnings))))
          (drover-unarchive (drover-find 'opencode "ses_a"))
          (should (equal (mapcar #'drover-session-id (drover-archived-sessions)) '("ses_a" "ses_b")))
          (drover-opencode-test-answer-archive "ses_a")
          (should (equal (mapcar #'drover-session-id (drover-archived-sessions)) '("ses_b")))
          (should-not warnings)
          (drover-unarchive (drover-find 'opencode "ses_b"))
          (drover-opencode-test-answer-archive "ses_b" (concat "Session is busy\n" (make-string 500000 ?x)))
          (should (equal (mapcar #'drover-session-id (drover-archived-sessions)) '("ses_b")))
          (should (= (length warnings) 1))
          (should (string-prefix-p "Could not restore Put away ses_b from the archive: PATCH /api/session/ses_b failed"
                                   (car warnings)))
          (should-not (string-search "\n" (car warnings)))
          (should (< (length (car warnings)) 400)))))))

(defun drover-opencode-test-target (function)
  "Return what FUNCTION, registered by the backend, runs for the local service."
  (cl-letf (((symbol-function 'drover-opencode--call-local) (lambda (target &rest _) target)))
    (funcall function)))

(ert-deftest drover-opencode-test-dispatch ()
  "The menu's S is drover's search, which searches OpenCode's sessions too."
  (let ((keys (mapcar (lambda (key)
                        (plist-get (cdr (transient-get-suffix 'drover-dispatch key)) :command))
                      '("l" "L" "p" "S"))))
    (should (equal keys '(drover-list drover-list-side drover-select-project drover-search))))
  (should (equal (mapcar (lambda (child) (plist-get (cdr child) :key))
                         (aref (transient-get-suffix 'drover-dispatch '(0 0)) 2))
                 '("j" "B" "b" "l" "L" "p" "S" "$" "X")))
  ;; opencode.el's search of open buffers stays, unbound.
  (should (fboundp 'opencode-consult-sessions))
  (should-not (ignore-errors (transient-get-suffix 'drover-dispatch 'opencode-consult-sessions)))
  (should (eq (drover-opencode-test-target (drover-backend-property 'opencode :search))
              #'drover-opencode--search))
  ;; The keys opencode.el's lists had are gone: the digits are drover's
  ;; own, opening the sessions of drover's list by number.
  (dolist (key '("1" "2" "3"))
    (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch key)) :command)
                'drover-list-open-numbered))))

;;;; Searching what was said

(defmacro drover-opencode-test-with-search (answer &rest body)
  "Run BODY with `opencode-search' and `opencode-search-sessions' stubbed.
ANSWER is a function of the route, `messages' or `sessions', the
arguments' plist, THEN and ELSE, called at once; the calls go to
`calls', newest first, as (ROUTE QUERY . ARGUMENTS), and each search
cancelled to `cancelled'.  The older and archived sessions a search
fetches are none, at once."
  (declare (indent 1) (debug t))
  `(let ((calls nil)
         (cancelled nil))
     (cl-flet ((stub (route)
                 (lambda (query &rest arguments)
                   (push (cons route (cons query arguments)) calls)
                   (funcall ,answer route arguments (plist-get arguments :then) (plist-get arguments :else))
                   (lambda () (push route cancelled)))))
       (cl-letf (((symbol-function 'opencode-search) (stub 'messages))
                 ((symbol-function 'opencode-search-sessions) (stub 'sessions))
                 ((symbol-function 'opencode-fetch-sessions)
                  (lambda (_query callback &optional _else) (funcall callback nil))))
         ,@body))))

(ert-deftest drover-opencode-test-search ()
  "The OpenCode backend has the service evaluate the whole query over each session, scoped."
  (drover-opencode-test-with (list (list :id "ses_1" :created 10.0 :updated 20.0 :activity 20.0)
                                   (list :id "ses_2" :created 10.0 :updated 30.0 :activity 30.0))
    (let ((drover-opencode--projects '(((id . "prj_drover") (name . "drover") (worktree . "/w/drover"))
                                       ((id . "prj_other") (name . "other") (worktree . "/w/other"))))
          (results nil))
      (drover-opencode-test-with-search
          (lambda (_route _arguments then _else)
            (funcall then (list (list :session-id "ses_2" :message-id "msg_9" :role 'user
                                      :snippet (propertize "the capybara swims" 'face 'opencode-search-match))
                                (list :session-id "ses_1")
                                (list :session-id "ses_gone" :message-id "msg_1" :snippet "capybara"))
                     '(:next nil :complete t)))
        (drover-search-text "capybara -otter (\"swims fast\" OR dive" (lambda (found) (setq results found)))
        ;; The query as the service reads it; archived sessions too.
        (pcase-let ((`(,route ,query . ,arguments) (car calls)))
          (should (eq route 'sessions))
          (should (equal query "capybara -otter (\"swims fast\" OR dive)"))
          (should (equal (plist-get arguments :limit) 100))
          (should-not (plist-member arguments :archived)))
        (should (equal (mapcar (lambda (entry) (list (drover-session-id (car entry)) (nth 1 entry)))
                               (plist-get results :sessions))
                       '(("ses_2" "the capybara swims") ("ses_1" nil))))
        (should (= (plist-get results :outside) 1))
        ;; Unarchived sessions only, as a scope may ask.
        (drover-opencode--search "capybara" (list :archived nil :limit 50) #'ignore)
        (should (equal (nthcdr 6 (car calls)) '(:limit 50 :archived nil)))
        ;; A project the filter names, archived sessions shown: both searched.
        (let ((drover-filter '(:project "drover"))
              (drover-show-archived t))
          (drover-opencode--search "capybara" (list :filter drover-filter :archived t :limit 50) #'ignore)
          (should (equal (nthcdr 6 (car calls)) '(:limit 50 :project "prj_drover"))))
        ;; Nothing searchable, or fields the service cannot read: nothing asked.
        (setq calls nil)
        (should-not (drover-opencode--search "\"*" nil #'ignore))
        (should-not (drover-opencode--search "(project:x OR y)" nil #'ignore))
        (should-not calls)))
    ;; A service predating whole sessions searches one term by message,
    ;; and fails any other query, saying why.
    (let ((outcome nil))
      (drover-opencode-test-with-search
          (lambda (route _arguments then else)
            (if (eq route 'sessions)
                (funcall else 'unsupported "No route")
              (funcall then (list (list :session-id "ses_1" :message-id "msg_2" :snippet "a capybara"))
                       '(:next nil :complete t))))
        (let ((cancel (drover-opencode--search "\"capy bara\"" nil (lambda (result) (push result outcome)))))
          (should (equal (mapcar (lambda (call) (list (car call) (cadr call))) calls)
                         '((messages "\"capy bara\"") (sessions "\"capy bara\""))))
          (should (equal (reverse outcome)
                         '(((:key (opencode . "ses_1") :snippet "a capybara" :position "msg_2")) done)))
          (funcall cancel)
          (should (equal cancelled '(messages))))
        (setq outcome nil)
        (drover-opencode--search "capybara -otter" nil (lambda (result) (push result outcome)))
        (should (equal (list (caar calls) (cadar calls) (nthcdr 6 (car calls)))
                       '(sessions "capybara -otter" (:limit 100 :archived nil))))
        (should (string-match-p "predates" (cadr (car outcome))))))
    ;; A service without the search tells nothing; one failing, once.
    (let ((results nil)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args) (push (apply #'format-message format args) messages))))
        (drover-opencode-test-with-search
            (lambda (_route _arguments _then else) (funcall else 'unsupported "No route"))
          (drover-search-text "capybara" (lambda (found) (setq results found)))
          (should results)
          (should-not (plist-get results :failed))
          (should-not messages))
        (drover-opencode-test-with-search
            (lambda (_route _arguments _then else) (funcall else 'failed (concat "Broken " (make-string 100000 ?x))))
          (setq results nil)
          (drover-search-text "capybara" (lambda (found) (setq results found)))
          (should (equal (mapcar #'car (plist-get results :failed)) '(opencode)))
          (should (length= messages 1))
          (should (< (length (car messages)) 400)))))
    ;; Without `opencode-search', nothing is searched.
    (cl-letf (((symbol-function 'opencode-search) nil))
      (fmakunbound 'opencode-search)
      (should-not (drover-opencode--search "capybara" nil #'ignore)))))

(ert-deftest drover-opencode-test-command-keys ()
  "opencode.el's hints name the keys of drover's menu."
  (let ((map (make-sparse-keymap)))
    (keymap-set map "C-'" #'drover-dispatch)
    (let ((global-map map)
          (opencode-command-keys-function #'drover-opencode--command-keys))
      (with-temp-buffer
        (use-global-map map)
        (unwind-protect
            (progn
              (should (equal (drover-opencode--command-keys 'opencode-respond) "C-' A"))
              (should (equal (drover-opencode--command-keys 'opencode-interrupt) "C-' K"))
              (should (equal (drover-opencode--command-keys 'opencode-revert-clear) "C-' Y"))
              (should-not (drover-opencode--command-keys 'opencode-new-worktree))
              (should (equal (substring-no-properties (opencode-command-keys 'opencode-respond)) "C-' A")))
          (use-global-map global-map)))))
  ;; Without a key for the menu, opencode.el falls back on its own keymaps.
  (let ((map (make-sparse-keymap)))
    (with-temp-buffer
      (let ((global-map map))
        (use-global-map map)
        (unwind-protect
            (should-not (drover-opencode--command-keys 'opencode-respond))
          (use-global-map global-map))))))

;;;; Installing and unloading

(ert-deftest drover-opencode-test-uninstall-and-install ()
  (drover-opencode-test-with nil
    (let ((session-buffer (generate-new-buffer " session")))
      (unwind-protect
          (progn
            (with-current-buffer session-buffer
              (opencode-session-mode)
              (drover-prompt-define 'schedule #'ignore))
            (drover-opencode--uninstall)
            (should-not opencode-command-keys-function)
            (should-not (memq #'drover-opencode--setup-session-buffer opencode-session-mode-hook))
            (with-current-buffer session-buffer
              (should-not drover-session-at-point-function)
              (should (equal drover-prompt-actions '((schedule . ignore)))))
            (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch "S")) :command)
                        'drover-search))
            (should (eq (plist-get (cdr (transient-get-suffix 'drover-dispatch "p")) :command)
                        'drover-select-project))
            (with-temp-buffer
              (opencode-session-mode)
              (should-not drover-prompt-actions))
            ;; Installing again sets up the buffers that exist.
            (drover-opencode--install)
            (with-current-buffer session-buffer
              (should (eq drover-session-at-point-function #'drover-opencode--buffer-session))
              (should (assq 'send drover-prompt-actions))
              (should (assq 'schedule drover-prompt-actions)))
            (should (memq #'drover-opencode--setup-session-buffer opencode-session-mode-hook))
            (should (eq opencode-command-keys-function #'drover-opencode--command-keys))
            (should (equal (plist-get (cdr (transient-get-suffix 'drover-dispatch "S")) :command)
                           'drover-search))
            ;; Installing twice adds nothing twice.
            (drover-opencode--install)
            (should (equal (mapcar (lambda (child) (plist-get (cdr child) :key))
                                   (aref (transient-get-suffix 'drover-dispatch '(0 0)) 2))
                           '("j" "B" "b" "l" "L" "p" "S" "$" "X"))))
        (kill-buffer session-buffer)
        (drover-opencode--install)))))

(ert-deftest drover-opencode-test-old-input-function-installed ()
  "drover quotes from earlier prompts in its prompt, unless the user chose a function."
  (drover-opencode-test-with nil
    (let ((opencode-old-input-function nil))
      (drover-opencode--install)
      (should (eq opencode-old-input-function #'drover-opencode-quote-old-input))
      (drover-opencode--uninstall)
      (should-not opencode-old-input-function)
      ;; What earlier versions installed gives way.
      (setq opencode-old-input-function #'drover-opencode-edit-old-input)
      (drover-opencode--install)
      (should (eq opencode-old-input-function #'drover-opencode-quote-old-input))
      (drover-opencode--uninstall)
      (should-not opencode-old-input-function)
      (setq opencode-old-input-function #'opencode-put-old-input)
      (drover-opencode--install)
      (should (eq opencode-old-input-function #'opencode-put-old-input))
      (drover-opencode--uninstall)
      (should (eq opencode-old-input-function #'opencode-put-old-input))
      (drover-opencode--install))))

(ert-deftest drover-opencode-test-withdrawn-function-installed ()
  "drover edits withdrawn prompts in its prompt, unless the user chose a function."
  (drover-opencode-test-with nil
    (let ((opencode-withdrawn-prompt-function nil))
      (drover-opencode--install)
      (should (eq opencode-withdrawn-prompt-function #'drover-opencode-edit-withdrawn))
      (drover-opencode--uninstall)
      (should-not opencode-withdrawn-prompt-function)
      (setq opencode-withdrawn-prompt-function #'opencode-put-old-input)
      (drover-opencode--install)
      (should (eq opencode-withdrawn-prompt-function #'opencode-put-old-input))
      (drover-opencode--uninstall)
      (should (eq opencode-withdrawn-prompt-function #'opencode-put-old-input))
      (drover-opencode--install))))

(ert-deftest drover-opencode-test-withdrawn-to-prompt ()
  "A withdrawn prompt goes to drover's prompt with its attachments, which go when sent.
They go to OpenCode sessions, each on its label; to others, the labels
go as text, which is told."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-opencode-test-with-buffers '("")
      (let ((drover-prompt-buffer-name "*drover opencode prompt test*")
            (drover-prompt-require-features nil)
            (org-mode-hook nil)
            (sent nil)
            (warnings nil)
            (text (opencode-inbox-payload-text
                   '((text . "see @notes.txt")
                     (files ((data . "bm90ZXM=") (mime . "text/plain") (name . "notes.txt")
                             (source (type . "uri") (uri . "file:///tmp/notes.txt"))
                             (mention (start . 4) (end . 14) (text . "@notes.txt"))))
                     (agents ((name . "explore")))))))
        (unwind-protect
            (cl-letf (((symbol-function 'drover-prompt--display) #'ignore)
                      ((symbol-function 'drover-prompt--schedule-refresh) #'ignore)
                      ((symbol-function 'drover-prompt--fetch-defaults) #'ignore)
                      ((symbol-function 'drover-warn)
                       (lambda (format-string &rest arguments)
                         (push (apply #'format-message format-string arguments) warnings)))
                      ((symbol-function 'opencode-session-send)
                       (lambda (text &rest arguments)
                         (push (list text (plist-get arguments :attachments)) sent))))
              (drover-opencode-edit-withdrawn text (car buffers))
              (with-current-buffer (drover-prompt-buffer)
                (should (equal (buffer-string) "see @notes.txt @explore"))
                (should (equal (plist-get drover-prompt--chosen-session :key) '(opencode . "ses_1")))
                (let ((content (drover-prompt-content)))
                  (should (equal (plist-get content :attachments)
                                 '((opencode :file ((uri . "file:///tmp/notes.txt") (name . "notes.txt")))
                                   (opencode :agent "explore"))))
                  ;; Deleting a label whole drops its attachment.
                  (goto-char (point-min))
                  (search-forward " @explore")
                  (delete-region (match-beginning 0) (match-end 0))
                  (should (= (length (plist-get (drover-prompt-content) :attachments)) 1))
                  (drover-prompt--deliver (drover-opencode-test-session "ses_1") nil
                                          (plist-get content :text) nil (plist-get content :attachments))
                  (should (equal sent '(("see @notes.txt @explore"
                                         ((:file ((uri . "file:///tmp/notes.txt") (name . "notes.txt")))
                                          (:agent "explore"))))))
                  (should-not warnings)
                  ;; Another backend's session gets the labels as text.
                  (let ((other nil))
                    (drover-test-register-simple
                     'other (lambda () (list (drover-test-session "o1" :backend 'other)))
                     :send (lambda (&rest arguments) (push arguments other)))
                    (drover-prompt--deliver (drover-test-session "o1" :backend 'other) nil
                                            "see @notes.txt" nil (plist-get content :attachments))
                    (should (equal (mapcar #'length other) '(3)))
                    (should (string-match-p "\\`2 attachments of OpenCode went to .* as text only\\'"
                                            (car warnings)))))))
          (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
            (kill-buffer prompt)))))))

(ert-deftest drover-opencode-test-attachment-files ()
  "The files OpenCode's attachments attach, for other hosts, and files of theirs attached here.
A file of this host is its file, a data URI its contents, a subagent
none; a file kept here goes to the service by its URI, with a prompt
submitted too."
  (let ((file (make-temp-file "drover-oc-attach" nil ".txt" "hi")))
    (unwind-protect
        (progn
          (pcase-let ((`(:name ,name :file ,found)
                       (drover-opencode--attachment-file
                        (list :file `((uri . ,(opencode--file-uri file)) (name . "x.txt"))))))
            (should (equal name "x.txt"))
            ;; The same file, by its inode: `file-equal-p' compares its
            ;; times too, and on macOS something reads a new file, its
            ;; access time changing between the two reads.
            (should (equal (file-attribute-file-identifier (file-attributes found))
                           (file-attribute-file-identifier (file-attributes file)))))
          (should (equal (drover-opencode--attachment-file
                          (list :file '((uri . "data:text/plain;base64,aGk=") (name . "y.txt"))))
                         (list :name "y.txt" :data "hi")))
          (should-not (drover-opencode--attachment-file (list :agent "explore")))
          (should-not (drover-opencode--attachment-file (list :file '((uri . "file:///nonexistent/z.txt")))))
          (should (equal (drover-opencode--attach-file nil file "x.txt")
                         (list :file `((uri . ,(opencode--file-uri file)) (name . "x.txt")))))
          (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
            (drover-opencode-test-with-buffers '("")
              (let ((sent nil)
                    (outcome nil))
                (cl-letf (((symbol-function 'opencode-session-send)
                           (lambda (text &rest keys)
                             (push (list text (plist-get keys :attachments)) sent)
                             (funcall (plist-get keys :then) nil))))
                  (drover-opencode--submit (drover-opencode-test-session "ses_1") "read it"
                                           (lambda () (setq outcome 'sent)) #'ignore
                                           (list (drover-opencode--attach-file nil file "x.txt"))))
                (should (eq outcome 'sent))
                (should (equal sent `(("read it" ((:file ((uri . ,(opencode--file-uri file))
                                                           (name . "x.txt"))))))))))))
      (delete-file file))))

(ert-deftest drover-opencode-test-ret-on-earlier-prompt ()
  "RET on an earlier prompt quotes in drover's prompt what the prompt key quotes there.
That is the line at point, or the region, as `drover-prompt-dwim' quotes
it; nothing is sent, and the session's input stays."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1") (drover-opencode-test-entry "ses_2"))
    (drover-opencode-test-with-buffers '("half typed" "")
      (let ((opencode-old-input-function #'drover-opencode-quote-old-input)
            (drover-prompt-buffer-name "*drover opencode prompt test*")
            (drover-prompt-require-features nil)
            (org-mode-hook nil)
            (transient-mark-mode t)
            (sent nil))
        (cl-flet ((quoted (thunk)
                    ;; What the prompt key adds there, from a prompt of its own.
                    (let ((drover-prompt-buffer-name "*drover opencode prompt expected*"))
                      (unwind-protect
                          (progn (funcall thunk)
                                 (with-current-buffer (drover-prompt-buffer) (buffer-string)))
                        (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
                          (kill-buffer prompt))))))
          (unwind-protect
              (cl-letf (((symbol-function 'drover-prompt--display) #'ignore)
                        ((symbol-function 'drover-prompt--schedule-refresh) #'ignore)
                        ((symbol-function 'drover-prompt--fetch-defaults) #'ignore)
                        ((symbol-function 'opencode-session-send)
                         (lambda (text &rest _) (push text sent))))
                (with-current-buffer (car buffers)
                  (let ((inhibit-read-only t))
                    (goto-char (point-min))
                    (insert (propertize "first line\nsecond line" 'opencode-prompt t) "\n"))
                  (goto-char (+ (point-min) 13))
                  (let ((expected (quoted #'drover-prompt-dwim)))
                    (should (string-match-p "second line" expected))
                    (should-not (string-match-p "first line" expected))
                    (opencode-send-input)
                    (should-not sent)
                    (should (equal (buffer-substring-no-properties (opencode-pmark) (point-max)) "half typed"))
                    (with-current-buffer (drover-prompt-buffer)
                      (should (equal (buffer-string) expected))
                      ;; Quoting chooses no session, as the prompt key does not.
                      (should-not drover-prompt--chosen-session)))
                  ;; The region, when active.
                  (kill-buffer (drover-prompt-buffer))
                  (goto-char (+ (point-min) 6))
                  (push-mark (point) t t)
                  (goto-char (+ (point-min) 17))
                  (let ((expected (quoted #'drover-prompt-dwim)))
                    (should (string-match-p "line\nsecond" expected))
                    (opencode-send-input)
                    (deactivate-mark)
                    (with-current-buffer (drover-prompt-buffer)
                      (should (equal (buffer-string) expected))))
                  (should-not sent)))
            (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
              (kill-buffer prompt))))))))

(ert-deftest drover-opencode-test-ret-anywhere-quotes-what-shows ()
  "RET on any line of the transcript quotes it in drover's prompt, as the prompt key does.
A region quotes what the transcript shows: text an overlay hides, such
as the blocks of a collapsed group, is left out, while the prompt key
quotes the buffer's text."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-opencode-test-with-buffers '("")
      (let ((opencode-old-input-function #'drover-opencode-quote-old-input)
            (drover-prompt-buffer-name "*drover opencode prompt test*")
            (drover-prompt-require-features nil)
            (org-mode-hook nil)
            (transient-mark-mode t)
            (sent nil))
        (cl-flet ((quoted (thunk)
                    (let ((drover-prompt-buffer-name "*drover opencode prompt expected*"))
                      (unwind-protect
                          (progn (funcall thunk)
                                 (with-current-buffer (drover-prompt-buffer) (buffer-string)))
                        (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
                          (kill-buffer prompt))))))
          (unwind-protect
              (cl-letf (((symbol-function 'drover-prompt--display) #'ignore)
                        ((symbol-function 'drover-prompt--schedule-refresh) #'ignore)
                        ((symbol-function 'drover-prompt--fetch-defaults) #'ignore)
                        ((symbol-function 'opencode-session-send)
                         (lambda (text &rest _) (push text sent))))
                (with-current-buffer (car buffers)
                  (let ((inhibit-read-only t))
                    (goto-char (point-min))
                    (insert "Shown line\nHidden block\n"))
                  (overlay-put (make-overlay (+ (point-min) 11) (+ (point-min) 24)) 'invisible t)
                  ;; The agent's line, as the prompt key quotes it.
                  (goto-char (+ (point-min) 26))
                  (let ((expected (quoted #'drover-prompt-dwim)))
                    (should (string-match-p "An answer" expected))
                    (opencode-send-input)
                    (with-current-buffer (drover-prompt-buffer)
                      (should (equal (buffer-string) expected))))
                  ;; A region over hidden text quotes what shows.
                  (kill-buffer (drover-prompt-buffer))
                  (goto-char (point-min))
                  (push-mark (point) t t)
                  (goto-char (+ (point-min) 33))
                  (let ((expected (quoted (lambda () (drover-prompt-add-context "Shown line\nAn answer")))))
                    (should (string-match-p "Shown line\nAn answer" expected))
                    (should-not (string-match-p "Hidden" expected))
                    (should (string-match-p "Hidden" (quoted #'drover-prompt-dwim)))
                    (opencode-send-input)
                    (deactivate-mark)
                    (with-current-buffer (drover-prompt-buffer)
                      (should (equal (buffer-string) expected))))
                  (should-not sent)))
            (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
              (kill-buffer prompt))))))))

;;;; The engine: models

(ert-deftest drover-opencode-test-default-variant ()
  "A model's default variant sends the effort a request without one sends."
  (cl-flet ((default (provider id &optional settings)
              (drover-model-default-variant (drover-opencode-fixtures-model provider id settings))))
    ;; OpenCode gives GPT-5 medium effort, GPT-6 nothing.
    (should (eq (default "openai" "gpt-5.5") 'medium))
    (should-not (default "openai" "gpt-6.1-sol-fast"))
    (should (eq (default "openai" "gpt-6.1-sol-fast" '((reasoningEffort . "high"))) 'high))
    ;; A model without variants has none to name.
    (should-not (default "opencode" "big-pickle" '((reasoningEffort . "high"))))
    ;; Claude 5.5 runs adaptive thinking at the API's default effort.
    (should (eq (default "anthropic" "claude-opus-5-5") 'medium))
    (should (eq (default "anthropic" "claude-sonnet-5-5") 'high))
    (should (eq (default "anthropic" "claude-sonnet-5-5" '((output_config (effort . "low")))) 'low))
    (should-not (default "anthropic" "claude-opus-5-5" '((thinking (type . "disabled")))))
    ;; Opus 4.6 thinks only when configured to.
    (should-not (default "anthropic" "claude-opus-4-6"))
    (should (eq (default "anthropic" "claude-opus-4-6" '((thinking (type . "adaptive")) (effort . "max")))
                'max))
    ;; Copilot decides Claude's effort unless it is configured.
    (should-not (default "github-copilot" "claude-opus-5.5"))
    (should (eq (default "github-copilot" "claude-opus-5.5" '((effort . "high"))) 'high))
    ;; Bedrock carries Claude's thinking in the request body; Converse ignores an effort setting.
    (should (eq (default "amazon-bedrock" "claude-opus-5-5") 'medium))
    (should (eq (default "amazon-bedrock" "claude-opus-5-5" '((effort . "low"))) 'medium)))
  ;; Adaptive thinking comes from binding thinking blocks, which the catalog can turn off.
  (let ((haiku `((id . "claude-haiku-5-5") (providerID . "anthropic")
                 (package . "@opencode/ai/providers/anthropic")
                 (settings (effort . "low"))
                 (variants . ,(drover-opencode-fixtures-claude-variants "low" "high")))))
    (should (eq (drover-model-default-variant (drover-opencode-model haiku nil)) 'low))
    (should-not (drover-model-default-variant
                 (drover-opencode-model (cons '(compatibility (supportsThinkingBlockBinding)) haiku)
                                        nil)))))

(ert-deftest drover-opencode-test-model ()
  "A catalog entry becomes a model naming its provider, variants and engines."
  (let ((gpt (drover-opencode-fixtures-model "openai" "gpt-5.5"))
        (opus (drover-opencode-fixtures-model "anthropic" "claude-opus-5-5"))
        (bedrock (drover-opencode-fixtures-model "amazon-bedrock" "claude-opus-5-5"))
        (pickle (drover-opencode-fixtures-model "opencode" "big-pickle")))
    (should (drover-model-p gpt))
    (should (equal (drover-model-provider-id gpt) "openai"))
    (should (equal (drover-model-provider-name gpt) "OpenAI"))
    (should (equal (drover-model-id gpt) "gpt-5.5"))
    (should (equal (drover-model-name gpt) "GPT-5.5"))
    (should (equal (drover-model-label gpt) "OpenAI: GPT-5.5"))
    ;; Each variant tells the effort it sends.
    (should (equal (drover-model-variants gpt)
                   '((none :effort "none") (low :effort "low") (medium :effort "medium")
                     (high :effort "high") (xhigh :effort "xhigh"))))
    (should (equal (cdr (assq 'max (drover-model-variants opus))) '(:effort "max")))
    (should (equal (cdr (assq 'low (drover-model-variants bedrock))) '(:effort "low")))
    ;; OpenCode runs any provider's model; the families' engines their own.
    (should (equal (drover-model-engines gpt) '(opencode codex)))
    (should (equal (drover-model-engines opus) '(opencode claude-code)))
    (should (equal (drover-model-engines pickle) '(opencode)))
    (should (equal (drover-model-id-for gpt 'opencode) "openai/gpt-5.5"))
    (should-not (drover-model-variants pickle))
    (should-not (drover-model-default-variant pickle)))
  ;; A variant sending no effort the paths know is a bare symbol.
  (let ((model (drover-opencode-model '((id . "m") (providerID . "p")
                                        (variants ((id . "fast") (body (service_tier . "priority")))))
                                      nil)))
    (should (equal (drover-model-variants model) '((fast))))
    (should-not (drover-model-provider-name model))))

(ert-deftest drover-opencode-test-variant-effort-candidates ()
  "An OpenCode variant offers the effort it sends, then its name."
  (let* ((defaults (drover-opencode-fixtures-defaults))
         (gpt (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5"))
         (bedrock (drover-opencode-fixtures-catalog-model defaults "amazon-bedrock" "claude-opus-5-5")))
    (should (equal (drover-model-effort-candidates gpt 'high) '("high" "high")))
    (should (equal (drover-model-effort-candidates bedrock 'low) '("low" "low")))
    (should (equal (drover-model-effort-candidates nil 'max) '("max")))))

(ert-deftest drover-opencode-test-model-ref ()
  "A model is referred to by provider and identifier, with the variant named."
  (let ((gpt (drover-opencode-fixtures-model "openai" "gpt-5.5")))
    (should (equal (drover-opencode-model-ref gpt) '((id . "gpt-5.5") (providerID . "openai"))))
    (should (equal (drover-opencode-model-ref gpt 'high)
                   '((id . "gpt-5.5") (providerID . "openai") (variant . "high"))))
    (should-not (drover-opencode-model-ref (drover-model-create :id "sonnet" :engines '(claude-code))))
    (should-not (drover-opencode-model-ref (drover-model-create :id "sonnet") 'high))))

(ert-deftest drover-opencode-test-ref-variants ()
  (should (eq (drover-opencode--ref-variant '((id . "m") (providerID . "p") (variant . "low"))) 'low))
  (should-not (drover-opencode--ref-variant '((id . "m") (providerID . "p") (variant . "default"))))
  (should-not (drover-opencode--ref-variant '((id . "m") (providerID . "p") (variant . ""))))
  (should-not (drover-opencode--ref-variant '((id . "m") (providerID . "p"))))
  (let ((ref '((id . "m") (providerID . "p") (variant . "low"))))
    (should (equal (drover-opencode--ref-with-variant ref 'high)
                   '((id . "m") (providerID . "p") (variant . "high"))))
    ;; The reference given is left alone.
    (should (equal ref '((id . "m") (providerID . "p") (variant . "low"))))
    (should (eq (drover-opencode--ref-with-variant ref nil) ref))))

(ert-deftest drover-opencode-test-ref-model ()
  "A reference resolves to the catalog's model, else to a bare one."
  (let* ((defaults (drover-opencode-fixtures-defaults))
         (catalog (plist-get defaults :catalog))
         (gpt (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))
    (should (eq (drover-opencode--ref-model '((id . "gpt-5.5") (providerID . "openai") (variant . "low"))
                                            catalog)
                gpt))
    (let ((retired (drover-opencode--ref-model '((id . "gpt-4") (providerID . "openai")) catalog)))
      (should (equal (drover-model-id retired) "gpt-4"))
      (should (equal (drover-model-provider-id retired) "openai"))
      (should (equal (drover-model-engines retired) '(opencode codex)))
      (should-not (drover-model-variants retired)))
    (should-not (drover-opencode--ref-model '((id . "gpt-5.5")) catalog))
    (should-not (drover-opencode--ref-model nil catalog))))

(ert-deftest drover-opencode-test-default-options ()
  "The catalogs give the default agent, each agent's pin and the default model."
  (should (equal (plist-get (drover-opencode-fixtures-defaults "plan") :agent) "plan"))
  ;; The default agent is the first the service lists that a session can run.
  (should (equal (plist-get (drover-opencode-fixtures-defaults "general") :agent) "build"))
  (should (equal (plist-get (drover-opencode-fixtures-defaults "compaction") :agent) "build"))
  (should (equal (plist-get (drover-opencode-fixtures-defaults) :agent) "build"))
  (should (equal (plist-get (drover-opencode--defaults-from
                             (seq-remove (lambda (agent) (equal (alist-get 'id agent) "build"))
                                         drover-opencode-fixtures-agents)
                             nil nil nil)
                            :agent)
                 "plan"))
  (let* ((defaults (drover-opencode-fixtures-defaults "plan"))
         (pin (cdr (assoc "plan" (plist-get defaults :agents)))))
    (should (eq (car pin) (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-6.1-sol-fast")))
    (should (eq (cdr pin) 'high))
    (should-not (assoc "build" (plist-get defaults :agents)))
    (should (eq (plist-get defaults :default-model)
                (drover-opencode-fixtures-catalog-model defaults "opencode" "big-pickle")))
    (should (equal (drover-model-label (plist-get defaults :default-model)) "OpenCode: Big Pickle"))
    (should (equal (mapcar #'car (drover-model-variants
                                  (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))
                   '(none low medium high xhigh))))
  ;; A default model missing from the catalog is still a full model.
  (let ((defaults (drover-opencode--defaults-from
                   nil nil drover-opencode-fixtures-providers
                   (drover-opencode-fixtures-model-info "openai" "gpt-5.5"))))
    (should-not (plist-get defaults :catalog))
    (should (equal (drover-model-label (plist-get defaults :default-model)) "OpenAI: GPT-5.5"))
    (should (eq (drover-model-default-variant (plist-get defaults :default-model)) 'medium))))

(ert-deftest drover-opencode-test-recorded-catalogs ()
  "The recorded catalogs resolve: build is the default agent and GPT-5 runs medium."
  (let ((defaults (drover-opencode--defaults-from
                   (alist-get 'data (drover-opencode-fixtures-recorded "agent.json"))
                   (alist-get 'data (drover-opencode-fixtures-recorded "model.json"))
                   (alist-get 'data (drover-opencode-fixtures-recorded "provider.json"))
                   nil)))
    (should (equal (plist-get defaults :agent) "build"))
    (should-not (plist-get defaults :agents))
    (let ((gpt5 (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5"))
          (gpt6 (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-6.1-sol"))
          (pickle (drover-opencode-fixtures-catalog-model defaults "opencode" "big-pickle")))
      (should (equal (drover-model-label gpt5) "OpenAI: GPT-5.5"))
      (should (eq (drover-model-default-variant gpt5) 'medium))
      (should (memq 'opencode (drover-model-engines gpt5)))
      (should (assq 'xhigh (drover-model-variants gpt6)))
      (should-not (drover-model-default-variant gpt6))
      (should-not (drover-model-variants pickle)))))

;;;; The engine: defaults

(defmacro drover-opencode-test-with-last (last &rest body)
  "Run BODY with opencode.el's cache telling LAST, a variable, as the service's last model."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'opencode-catalog)
              (let ((catalog (symbol-function 'opencode-catalog)))
                (lambda (kind &optional directory)
                  (if (eq kind 'last) ,last (funcall catalog kind directory))))))
     ,@body))

(ert-deftest drover-opencode-test-precedence ()
  "A pick wins, then the agent's pin, then the service's last model, then the default model."
  (let* ((defaults (drover-opencode-fixtures-defaults "build"))
         (gpt5 (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5"))
         (sol (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-6.1-sol-fast"))
         (pickle (drover-opencode-fixtures-catalog-model defaults "opencode" "big-pickle"))
         (last nil))
    (drover-opencode-test-with-last last
      (should (equal (drover-opencode--resolve defaults nil nil nil)
                     (list :agent "build" :model pickle :variant nil)))
      (setq last '((id . "gpt-5.5") (providerID . "openai") (variant . "low")))
      (should (equal (drover-opencode--resolve defaults nil nil nil)
                     (list :agent "build" :model gpt5 :variant 'low)))
      ;; A variant the catalog proves the model lacks gives way to its default.
      (setq last '((id . "gpt-5.5") (providerID . "openai") (variant . "max")))
      (should (eq (plist-get (drover-opencode--resolve defaults nil nil nil) :variant) 'medium))
      ;; The plan agent's pin outranks the last model.
      (should (equal (drover-opencode--resolve defaults "plan" nil nil)
                     (list :agent "plan" :model sol :variant 'high)))
      ;; A picked model runs its own default variant; a picked variant wins.
      (should (equal (drover-opencode--resolve defaults "plan" gpt5 nil)
                     (list :agent "plan" :model gpt5 :variant 'medium)))
      (should (eq (plist-get (drover-opencode--resolve defaults "plan" nil 'low) :variant) 'low))
      ;; Through the engine registry, as the prompt resolves.
      (should (equal (drover-engine-resolve 'opencode defaults "plan" nil nil)
                     (list :agent "plan" :model sol :variant 'high))))))

(ert-deftest drover-opencode-test-chosen-model-runs-its-saved-effort ()
  "A model chosen without an effort runs the one the service saved for it, as the TUI does.
An effort chosen wins, and one the model lacks gives way to its default."
  (let* ((defaults (drover-opencode-fixtures-defaults "build"))
         (gpt5 (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5"))
         (saved '((openai/gpt-5.5 . "low")))
         (asked nil))
    (cl-letf (((symbol-function 'opencode-catalog)
               (let ((catalog (symbol-function 'opencode-catalog)))
                 (lambda (kind &optional directory)
                   (if (eq kind 'variants)
                       (progn (push directory asked) saved)
                     (funcall catalog kind directory))))))
      (should (equal (drover-opencode--resolve defaults "plan" gpt5 nil)
                     (list :agent "plan" :model gpt5 :variant 'low)))
      (should (equal asked (list (plist-get defaults :directory))))
      (should (eq (plist-get (drover-opencode--resolve defaults nil gpt5 'high) :variant) 'high))
      (should (equal (drover-opencode--new-session-model defaults nil gpt5 nil)
                     '((id . "gpt-5.5") (providerID . "openai") (variant . "low"))))
      (should (equal (drover-opencode--new-session-model defaults nil gpt5 'high)
                     '((id . "gpt-5.5") (providerID . "openai") (variant . "high"))))
      (setq saved '((openai/gpt-5.5 . "max")))
      (should (eq (plist-get (drover-opencode--resolve defaults nil gpt5 nil) :variant) 'medium))
      (should (equal (drover-opencode--new-session-model defaults nil gpt5 nil)
                     '((id . "gpt-5.5") (providerID . "openai")))))))

(ert-deftest drover-opencode-test-last-model-the-catalog-lacks ()
  "The service's last model shows though the catalog lacks it: the service decides what runs.
A catalog filling in, as a new directory's does while its plugins load,
must not replace it with another model."
  (let* ((defaults (drover-opencode-fixtures-defaults "build"))
         (last '((id . "claude-opus-5-5") (providerID . "ai-gateway-anthropic") (variant . "high"))))
    (drover-opencode-test-with-last last
      (dolist (resolved (list (drover-opencode--resolve defaults nil nil nil)
                              (drover-opencode--resolve nil nil nil nil)))
        (should (equal (drover-model-provider-id (plist-get resolved :model)) "ai-gateway-anthropic"))
        (should (equal (drover-model-id (plist-get resolved :model)) "claude-opus-5-5"))
        (should (eq (plist-get resolved :variant) 'high))))))

(ert-deftest drover-opencode-test-default-is-the-last-choice ()
  "Only a choice tells the service a new last model, not a prompt.
Prompts to a session on another model, as a reply in an older session
or a scheduled prompt, sent through opencode.el, tell nothing; a switch
of model in a session, as drover's prompt or opencode.el's input makes,
tells the service once it took the switch."
  (let ((defaults (drover-opencode-fixtures-defaults "build")))
    (drover-opencode-test-with-session
      (let ((sonnet (drover-opencode-fixtures-catalog-model defaults "anthropic" "claude-sonnet-5-5")))
        (should sonnet)
        (with-current-buffer buffer
          (setq opencode-session-model
                '((id . "claude-opus-5-5") (providerID . "anthropic") (variant . "high"))))
        (cl-letf (((symbol-function 'opencode-events-reopen) #'ignore))
          (drover-backend-call session :send "a reply" nil)
          (drover-backend-call session :submit "a scheduled prompt" #'ignore #'ignore))
        (should (equal (mapcar #'car posts)
                       '("/api/session/ses_1/prompt" "/api/session/ses_1/prompt")))
        ;; A switch is a choice.
        (setq posts nil pending nil)
        (drover-opencode-test-apply session (list :model sonnet))
        (should (equal (mapcar #'car posts) '("/api/session/ses_1/model")))
        (answer)
        (should (equal posts '(("/api/session/ses_1/model"
                                (model (id . "claude-sonnet-5-5") (providerID . "anthropic")))
                               ("/api/experimental/model/last" (id . "claude-sonnet-5-5") (providerID . "anthropic")))))))))

(defmacro drover-opencode-test-with-service (&rest body)
  "Run BODY with every OpenCode catalog fetch and request recorded, never sent.
`fetches' collects (KIND CALLBACK DIRECTORY ELSE) and `requests' (METHOD
PATH . KEYS), newest first; `warnings' the warnings of drover."
  (declare (indent 0) (debug t))
  `(let (fetches requests warnings)
     (cl-letf (((symbol-function 'opencode-catalog-fetch)
                (lambda (kind callback &optional directory else)
                  (push (list kind callback directory else) fetches)))
               ((symbol-function 'opencode-request)
                (lambda (method path &rest keys) (push (cons method (cons path keys)) requests)))
               ((symbol-function 'opencode-request-sync)
                (lambda (&rest _) (ert-fail "Unexpected synchronous request")))
               ((symbol-function 'drover-warn)
                (lambda (format-string &rest args)
                  (push (apply #'format format-string args) warnings))))
       ,@body)))

(ert-deftest drover-opencode-test-fetch-defaults ()
  "Defaults arrive once every answer did, in either order; a failed default model is unset."
  (dolist (reverse-order '(nil t))
    (drover-opencode-test-with-service
      (let ((delivered nil)
            (directory "/work/drover/"))
        (drover-opencode--fetch-defaults directory (lambda (defaults) (push defaults delivered)))
        ;; The service's last model and saved variants too, into opencode.el's cache.
        (should (equal (sort (mapcar #'car fetches) #'string<) '(agent last model provider variants)))
        (should (equal (mapcar #'cadr requests) '("/api/model/default")))
        ;; Every request is scoped to the directory, so its configuration applies.
        (dolist (fetch fetches)
          (should (equal (nth 2 fetch) directory)))
        (dolist (request requests)
          (should (equal (plist-get (cddr request) :directory) directory))
          (should (plist-member (cddr request) :buffer))
          (should-not (plist-get (cddr request) :buffer)))
        (let ((answers
               (append
                (mapcar (lambda (fetch)
                          (lambda ()
                            (funcall (nth 1 fetch)
                                     (pcase (car fetch)
                                       ('agent drover-opencode-fixtures-agents)
                                       ('model drover-opencode-fixtures-models)
                                       ('provider drover-opencode-fixtures-providers)
                                       ('last '((id . "gpt-5.5") (providerID . "openai")))
                                       ('variants '((openai/gpt-5.5 . "low")))))))
                        fetches)
                (mapcar (lambda (request)
                          (lambda ()
                            (funcall (plist-get (cddr request) (if reverse-order :else :then))
                                     (if reverse-order
                                         'failure
                                       `((data . ,(drover-opencode-fixtures-model-info
                                                   "openai" "gpt-5.5")))))))
                        requests))))
          (dolist (answer (if reverse-order (reverse answers) answers))
            (should-not delivered)
            (funcall answer))
          (should (= (length delivered) 1))
          (let ((defaults (car delivered)))
            (should (equal (plist-get defaults :agent) "build"))
            (should (equal (length (plist-get defaults :catalog))
                           (length drover-opencode-fixtures-models)))
            (if reverse-order
                (should-not (plist-get defaults :default-model))
              (should (equal (drover-model-id (plist-get defaults :default-model)) "gpt-5.5")))))
        (should-not warnings)))))

(ert-deftest drover-opencode-test-fetch-defaults-failures ()
  "A catalog that never arrives delivers nothing; nothing signals."
  (drover-opencode-test-with-service
    (let ((delivered nil))
      (drover-opencode--fetch-defaults "/work/" (lambda (defaults) (push defaults delivered)))
      ;; The model catalog failed: opencode.el reports it, and never calls back.
      (dolist (fetch fetches)
        (unless (eq (car fetch) 'model)
          (funcall (nth 1 fetch) nil)))
      (funcall (plist-get (cddr (car requests)) :else) 'failure)
      (should-not delivered)))
  (drover-opencode-test-with-service
    (cl-letf (((symbol-function 'opencode-catalog-fetch) (lambda (&rest _) (error "No service"))))
      (drover-opencode--fetch-defaults "/work/" (lambda (_) (ert-fail "Delivered")))
      (should (string-match-p "defaults of /work/: No service" (car warnings)))))
  ;; Data the defaults cannot be made of is reported, from the process filter.
  (drover-opencode-test-with-service
    (let ((delivered nil))
      (drover-opencode--fetch-defaults "/work/" (lambda (defaults) (push defaults delivered)))
      (dolist (fetch fetches)
        (funcall (nth 1 fetch) (if (eq (car fetch) 'model) '(((id . 1) (variants ((id . 2))))) nil)))
      (funcall (plist-get (cddr (car requests)) :else) 'failure)
      (should-not delivered)
      (should (string-match-p "Could not read the OpenCode defaults of /work/" (car warnings))))))

(ert-deftest drover-opencode-test-last-used ()
  "OpenCode was last used when a session last changed in its database."
  (drover-test-with-homes
    (should-not (drover-opencode--last-used))
    (make-directory (file-name-directory drover-opencode-database) t)
    (if (not (and (fboundp 'sqlite-available-p) (sqlite-available-p)))
        (progn
          (drover-test-write drover-opencode-database "")
          (set-file-times drover-opencode-database (seconds-to-time 2500000))
          (should (= (drover-opencode--last-used) 2500000.0)))
      (let ((db (sqlite-open drover-opencode-database)))
        (sqlite-execute db "create table session (id text, time_updated integer)")
        (sqlite-execute db "insert into session values ('a', 9000000000)")
        (sqlite-close db))
      ;; An OpenCode 1 database has no session_v2 table yet: its files' times stand in.
      (set-file-times drover-opencode-database (seconds-to-time 2500000))
      (should (= (drover-opencode--last-used) 2500000.0))
      (drover-test-write (concat drover-opencode-database "-wal") "")
      (set-file-times (concat drover-opencode-database "-wal") (seconds-to-time 2600000))
      (should (= (drover-opencode--last-used) 2600000.0))
      (let ((db (sqlite-open drover-opencode-database)))
        (sqlite-execute db (concat "create table session_v2 (id text primary key, project_id text,"
                                   " parent_id text, directory text, title text, agent text,"
                                   " model text, time_created integer, time_updated integer)"))
        (sqlite-close db))
      ;; An empty table tells nothing either.
      (set-file-times drover-opencode-database (seconds-to-time 2500000))
      (should (= (drover-opencode--last-used) 2600000.0))
      (let ((db (sqlite-open drover-opencode-database)))
        (sqlite-execute db (concat "insert into session_v2 values"
                                   " ('ses_a', 'p', null, '/a', 'A', 'build', null, 1000, 4000000000),"
                                   " ('ses_b', 'p', 'ses_a', '/a', 'B', 'plan', null, 500, 1000)"))
        (sqlite-close db))
      (should (= (drover-opencode--last-used) 4000000.0)))))

;;;; The engine: registration, catalogs and agents

(ert-deftest drover-opencode-test-engine-registered ()
  "Loading the backend registers the engine and its catalog source."
  (let ((engine (alist-get 'opencode (default-value 'drover--engines))))
    (should (equal (plist-get engine :label) "OpenCode"))
    (should (eq (drover-opencode-test-target (plist-get engine :defaults)) #'drover-opencode--fetch-defaults))
    (should (eq (drover-opencode-test-target (plist-get engine :resolve)) #'drover-opencode--resolve))
    (should (eq (drover-opencode-test-target (plist-get engine :agents)) #'drover-opencode--agents))
    (should (eq (drover-opencode-test-target (plist-get engine :agents-later)) #'drover-opencode--agents-later))
    (should (eq (drover-opencode-test-target (plist-get engine :last-used)) #'drover-opencode--last-used))
    (should (plist-get engine :model-resets-variant))
    ;; Its defaults are fetched, not read from local files.
    (should-not (plist-get engine :volatile)))
  ;; OpenCode's catalog is the service's, not a live session's: it is
  ;; not remembered.
  (should (member '(opencode 0 drover-opencode--catalog-source nil)
                  (default-value 'drover--model-sources)))
  (drover-test-with-engines
    (drover-opencode--register-engine)
    (should (equal (drover-engines) '(opencode)))
    (should (equal (drover-engine-label 'opencode) "OpenCode"))
    (should (equal drover--model-sources '((opencode 0 drover-opencode--catalog-source nil))))))

(ert-deftest drover-opencode-test-engine-unregistered ()
  "Unregistering keeps the sources other front ends give the engine."
  (drover-test-with-engines
    (let ((shells (lambda (_directory) nil)))
      (drover-opencode--register-engine)
      (drover-register-model-source 'opencode shells 10)
      (drover-opencode--unregister-engine)
      (should (equal (drover-engines) '(opencode)))
      (should (equal (drover-engine-label 'opencode) "OpenCode"))
      (should-not (drover-engine-property 'opencode :defaults))
      (should (equal drover--model-sources (list (list 'opencode 10 shells nil))))
      ;; Without them, the engine goes.
      (drover-unregister-model-source 'opencode shells)
      (drover-opencode--register-engine)
      (drover-opencode--unregister-engine)
      (should-not (drover-engines))
      (should-not drover--model-sources))))

(defmacro drover-opencode-test-with-catalogs (catalogs &rest body)
  "Run BODY with opencode.el's catalogs answering from CATALOGS, at once.
CATALOGS is an alist (KIND . CATALOG); a kind missing from it never
answers.  `fetches' collects (KIND DIRECTORY), newest first, and
`reports' the errors reported."
  (declare (indent 1) (debug t))
  `(let ((catalogs ,catalogs)
         fetches reports)
     (cl-letf (((symbol-function 'opencode-catalog-fetch)
                (lambda (kind callback &optional directory _else)
                  (push (list kind directory) fetches)
                  (when-let* ((entry (assq kind catalogs)))
                    (funcall callback (cdr entry)))))
               ((symbol-function 'opencode-primary-agents) #'drover-opencode-fixtures-primary-agents)
               ((symbol-function 'opencode-report-error) (lambda (text) (push text reports))))
       ,@body)))

(ert-deftest drover-opencode-test-model-source ()
  "The catalogs of a directory are the engine's models."
  (drover-test-with-engines
    (drover-opencode--register-engine)
    (drover-opencode-test-with-catalogs `((model . ,drover-opencode-fixtures-models)
                                         (provider . ,drover-opencode-fixtures-providers))
      (let ((models (drover-models "/work/drover/")))
        (should (equal (mapcar #'drover-model-label models)
                       '("OpenAI: GPT-5.5" "OpenAI: GPT-6.1 Sol Fast" "OpenCode: Big Pickle"
                         "Anthropic: Claude Opus 5.5" "Anthropic: Claude Sonnet 5.5"
                         "Anthropic: Claude Opus 4.6" "GitHub Copilot: Claude Opus 5.5"
                         "Amazon Bedrock: Claude Opus 5.5")))
        (should (eq (drover-model-default-variant (car models)) 'medium))
        (should (equal (sort (mapcar #'car fetches) #'string<) '(model provider)))
        (dolist (fetch fetches)
          (should (equal (cadr fetch) "/work/drover/")))))
    ;; Without a model catalog, the source does not answer, so another may.
    (let ((drover-opencode-timeout 0.05))
      (drover-opencode-test-with-catalogs nil
        (should-not (drover-models "/work/drover/"))))))

(ert-deftest drover-opencode-test-model-source-at-once ()
  "Asked at once, the catalogs come from the cache, and their arrival is told.
The prompt's target picker waited in every candidate for the catalogs
of a location that never answered, and showed no candidate."
  (drover-test-with-engines
    (drover-opencode--register-engine)
    (let* ((cached nil)
           (failed nil)
           (pending nil)
           (followers nil)
           (changed 0)
           (drover-opencode--awaited (make-hash-table :test #'equal))
           (drover-models-changed-hook (list (lambda (engine) (when (eq engine 'opencode) (cl-incf changed))))))
      (cl-letf (((symbol-function 'opencode-catalog-ensure)
                 (lambda (kind _directory &optional then)
                   (unless (or (assq kind cached) (memq kind failed)) (cl-pushnew kind pending))
                   (when (and then (memq kind pending)) (push (cons kind then) followers))
                   (alist-get kind cached)))
                ((symbol-function 'opencode-catalog-pending-p) (lambda (kind &optional _) (memq kind pending)))
                ((symbol-function 'opencode-catalog-fetch) (lambda (&rest _) (ert-fail "Waited for a catalog"))))
        (cl-flet ((arrive (kind catalog)
                    (push (cons kind catalog) cached)
                    (setq pending (delq kind pending))
                    (dolist (follower (seq-filter (lambda (entry) (eq (car entry) kind)) followers))
                      (setq followers (delq follower followers))
                      (funcall (cdr follower)))))
          (let ((drover-models-at-once t))
            (should-not (drover-models "/work/drover/"))
            (should (drover-models-coming-p 'opencode "/work/drover/"))
            ;; Asked again meanwhile, each fetch is followed once.
            (should-not (drover-models "/work/drover/"))
            (should (length= followers 2)))
          (arrive 'model drover-opencode-fixtures-models)
          ;; The provider catalog is still on its way.
          (should (zerop changed))
          (arrive 'provider drover-opencode-fixtures-providers)
          (should (= changed 1))
          (should-not followers)
          (should-not (drover-models-coming-p 'opencode "/work/drover/"))
          (let ((drover-models-at-once t))
            (should (equal (mapcar #'drover-model-label (drover-models "/work/drover/"))
                           (mapcar #'drover-model-label
                                   (drover-opencode--catalog-models drover-opencode-fixtures-models
                                                                    drover-opencode-fixtures-providers))))
            (should-not (drover-models-coming-p 'opencode "/work/drover/")))
          ;; A fetch failing settles too: the models are no longer on their way.
          (setq cached nil changed 0)
          (let ((drover-models-at-once t))
            (should-not (drover-models "/work/elsewhere/"))
            (should (drover-models-coming-p 'opencode "/work/elsewhere/")))
          (setq pending nil failed '(model provider))
          (dolist (follower followers) (funcall (cdr follower)))
          (should (= changed 1))
          (let ((drover-models-at-once t))
            (should-not (drover-models "/work/elsewhere/"))
            (should-not (drover-models-coming-p 'opencode "/work/elsewhere/"))))))))

(ert-deftest drover-opencode-test-catalog-wait ()
  "Waiting for a catalog is bounded, and a failure is reported."
  (let ((drover-opencode-timeout 0.1))
    (drover-opencode-test-with-catalogs nil
      (let ((start (float-time)))
        (should-not (drover-opencode--catalog-wait 'agent "/work/"))
        (should (< (- (float-time) start) 1.5))))
    (drover-opencode-test-with-catalogs '((agent))
      ;; An empty catalog is no catalog.
      (should-not (drover-opencode--catalog-wait 'agent "/work/")))
    (let (reports)
      (cl-letf (((symbol-function 'opencode-catalog-fetch)
                 (lambda (_kind _callback &optional _directory else)
                   (funcall else (opencode-error--make :method 'get :path "/api/agent" :message "Down"))))
                ((symbol-function 'opencode-report-error) (lambda (text) (push text reports))))
        (should-not (drover-opencode--catalog-wait 'agent "/work/"))
        (should (string-match-p "/api/agent failed: Down" (car reports)))))
    (drover-opencode-test-with-catalogs `((agent . ,drover-opencode-fixtures-agents))
      (should (equal (drover-opencode--catalog-wait 'agent "/work/") drover-opencode-fixtures-agents)))))

(ert-deftest drover-opencode-test-catalog-fetch-once ()
  "A catalog fetched without waiting calls back once, with nil on timeout."
  (let ((drover-opencode-timeout 0.05)
        (pending nil)
        (answers nil))
    (cl-letf (((symbol-function 'opencode-catalog-fetch)
               (lambda (_kind callback &optional _directory _else) (setq pending callback))))
      (drover-opencode--catalog-fetch 'agent "/work/" (lambda (catalog) (push catalog answers)))
      (should-not answers)
      (let ((deadline (+ (float-time) 2)))
        (while (and (not answers) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should (equal answers '(nil)))
      ;; A late answer is ignored.
      (funcall pending drover-opencode-fixtures-agents)
      (should (equal answers '(nil)))
      ;; An answer in time cancels the timeout.
      (setq answers nil)
      (drover-opencode--catalog-fetch 'agent "/work/" (lambda (catalog) (push catalog answers)))
      (funcall pending '(((id . "build"))))
      (sleep-for 0.1)
      (should (equal answers '((((id . "build"))))))))
  ;; A fetch that signals leaves no timer behind to call back later.
  (let ((drover-opencode-timeout 0.05)
        (answers nil))
    (cl-letf (((symbol-function 'opencode-catalog-fetch) (lambda (&rest _) (error "No service"))))
      (should-error (drover-opencode--catalog-fetch 'agent "/work/" (lambda (c) (push c answers))))
      (sleep-for 0.1)
      (should-not answers))))

(ert-deftest drover-opencode-test-agents ()
  "The engine offers the agents a session of the directory can run."
  (drover-opencode-test-with-catalogs `((agent . ,drover-opencode-fixtures-agents))
    (should (equal (drover-opencode--agents "/work/drover/") '("build" "plan")))
    (should (equal fetches '((agent "/work/drover/")))))
  (let ((drover-opencode-timeout 0.05))
    (drover-opencode-test-with-catalogs nil
      (should-not (drover-opencode--agents "/work/drover/")))))

(ert-deftest drover-opencode-test-agents-later ()
  "The engine tells its agents through a callback, never waiting, for what runs outside a command."
  (let ((answers nil))
    (drover-opencode-test-with-catalogs `((agent . ,drover-opencode-fixtures-agents))
      ;; Those a session can run: neither subagents nor hidden ones.
      (drover-opencode--agents-later "/work/drover/" (lambda (names) (push names answers)))
      (should (equal answers '(("build" "plan"))))
      (should (equal fetches '((agent "/work/drover/")))))
    ;; A catalog that does not arrive tells none, once its time is up, and nothing waited.
    (setq answers nil)
    (let ((drover-opencode-timeout 0.05))
      (drover-opencode-test-with-catalogs nil
        (drover-opencode--agents-later "/work/drover/" (lambda (names) (push (or names 'none) answers)))
        (should-not answers)
        (let ((deadline (+ (float-time) 2)))
          (while (and (not answers) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal answers '(none)))))))

;;;; Prompt operations: running sessions

(defmacro drover-opencode-test-with-session (&rest body)
  "Run BODY with `session' a running OpenCode session on build and GPT-5.5.
`buffer' is its buffer.  The stubbed service answers each request once
`answer' is called, in the buffer that made it, as `opencode-request'
does; `posts' collects (PATH . BODY), oldest first, `pending' the
requests not answered yet, and `warnings' the warnings of drover,
newest first."
  (declare (indent 0) (debug t))
  `(drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
     (let ((buffer (generate-new-buffer " *opencode session*"))
           posts pending warnings)
       (unwind-protect
           (cl-flet ((answer ()
                       (let ((request (pop pending)))
                         (with-current-buffer (plist-get (cdr request) :requested-in)
                           (funcall (plist-get (cdr request) :then) nil)))))
             (with-current-buffer buffer
               (setq-local opencode-session-id "ses_1"
                           opencode-session-agent "build"
                           opencode-session-model '((id . "gpt-5.5") (providerID . "openai"))))
             (puthash "ses_1" buffer opencode-session-buffers)
             (cl-letf (((symbol-function 'opencode-catalog-fetch)
                        (lambda (_kind callback &optional _directory _else)
                          (funcall callback drover-opencode-fixtures-agents)))
                       ((symbol-function 'opencode-primary-agents)
                        #'drover-opencode-fixtures-primary-agents)
                       ((symbol-function 'opencode-request)
                        (lambda (method path &rest keys)
                          (should (eq method 'post))
                          (setq posts (append posts (list (cons path (plist-get keys :body))))
                                pending (append pending
                                                (list (cons path (append keys (list :requested-in
                                                                                    (current-buffer)))))))))
                       ((symbol-function 'drover-warn)
                        (lambda (format-string &rest args)
                          (push (apply #'format format-string args) warnings))))
               (let ((session (drover-opencode-test-session "ses_1")))
                 ,@body)))
         (kill-buffer buffer)))))

(defun drover-opencode-test-apply (session options)
  "Apply OPTIONS to SESSION through the backend.
Return a function telling how many times the backend called back."
  (let ((done nil))
    (drover-backend-call session :apply-options options (lambda () (setq done (1+ (or done 0)))))
    (lambda () done)))

(ert-deftest drover-opencode-test-session-takes-options-in-order ()
  "A running session switches agent, then model, and only then takes the prompt."
  (let ((defaults (drover-opencode-fixtures-defaults "build")))
    (drover-opencode-test-with-session
      ;; The plan agent's pin follows the switch.
      (let ((done (drover-opencode-test-apply session '(:agent "plan" :model nil :variant nil))))
        (should (equal posts '(("/api/session/ses_1/agent" (agent . "plan")))))
        (answer)
        (should-not (funcall done))
        (should (equal (cdr (car (last posts)))
                       '((model (id . "gpt-6.1-sol-fast") (providerID . "openai") (variant . "high")))))
        (answer)
        (should (eql (funcall done) 1)))
      (should (equal (buffer-local-value 'opencode-session-model buffer)
                     '((id . "gpt-6.1-sol-fast") (providerID . "openai") (variant . "high"))))
      ;; A pin is the agent's: the service is told no last model.
      (should-not (assoc "/api/experimental/model/last" posts))
      ;; An explicit model and variant replace the pin.
      (setq posts nil)
      (with-current-buffer buffer
        (setq opencode-session-agent "build"))
      (let ((done (drover-opencode-test-apply
                   session (list :agent "plan"
                                 :model (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")
                                 :variant 'xhigh))))
        (answer)
        (answer)
        (should (eql (funcall done) 1)))
      ;; Chosen, they are the service's last model.
      (should (equal (mapcar #'cdr posts)
                     '(((agent . "plan"))
                       ((model (id . "gpt-5.5") (providerID . "openai") (variant . "xhigh")))
                       ((id . "gpt-5.5") (providerID . "openai") (variant . "xhigh")))))
      ;; A model alone.
      (setq posts nil pending nil)
      (let ((done (drover-opencode-test-apply
                   session (list :model (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))))
        (answer)
        (should (eql (funcall done) 1)))
      (should (equal (mapcar #'cdr posts) '(((model (id . "gpt-5.5") (providerID . "openai")))
                                            ((id . "gpt-5.5") (providerID . "openai")))))
      ;; A model alone runs the effort the service saved for it.
      (setq posts nil pending nil)
      (cl-letf (((symbol-function 'opencode-catalog)
                 (let ((catalog (symbol-function 'opencode-catalog)))
                   (lambda (kind &optional directory)
                     (if (eq kind 'variants) '((openai/gpt-5.5 . "low")) (funcall catalog kind directory))))))
        (let ((done (drover-opencode-test-apply
                     session (list :model (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))))
          (answer)
          (should (eql (funcall done) 1))))
      (should (equal (mapcar #'cdr posts) '(((model (id . "gpt-5.5") (providerID . "openai") (variant . "low")))
                                            ((id . "gpt-5.5") (providerID . "openai") (variant . "low")))))
      (should-not warnings))))

(ert-deftest drover-opencode-test-session-variant-and-refusals ()
  "A lone variant keeps the model; unknown agents and refused switches still send."
  (drover-opencode-test-with-session
    (let ((done (drover-opencode-test-apply session '(:variant low))))
      (should (equal posts '(("/api/session/ses_1/model"
                              (model (id . "gpt-5.5") (providerID . "openai") (variant . "low"))))))
      (answer)
      (should (eql (funcall done) 1)))
    ;; The variant chosen is the service's last model, told once the switch is taken.
    (should (equal (car (last posts)) '("/api/experimental/model/last" (id . "gpt-5.5") (providerID . "openai") (variant . "low"))))
    ;; An agent the directory lacks is reported; the current agent switches nothing.
    (setq posts nil pending nil)
    (let ((done (drover-opencode-test-apply session '(:agent "missing"))))
      (should (eql (funcall done) 1))
      (should-not posts)
      (should (string-match-p "refused agent missing (.*cannot run as agent missing)"
                              (car warnings))))
    (let ((done (drover-opencode-test-apply session '(:agent "build"))))
      (should (eql (funcall done) 1))
      (should-not posts))
    ;; A refused switch is reported and the prompt still goes out.
    (let ((done (drover-opencode-test-apply session '(:variant high))))
      (funcall (plist-get (cdr (pop pending)) :else) "HTTP 400")
      (should (eql (funcall done) 1))
      (should (string-match-p "refused variant high (HTTP 400)" (car warnings)))
      (should (equal (alist-get 'variant (buffer-local-value 'opencode-session-model buffer)) "low")))
    ;; A variant with no model to run on.
    (with-current-buffer buffer
      (setq opencode-session-model nil))
    (let ((done (drover-opencode-test-apply session '(:variant high))))
      (should (eql (funcall done) 1))
      (should (string-match-p "names no model to run variant high on"
                              (car warnings))))
    ;; Nothing chosen, nothing asked.
    (setq posts nil)
    (should (eql (funcall (drover-opencode-test-apply session '(:agent nil :model nil :variant nil))) 1))
    (should-not posts)))

(ert-deftest drover-opencode-test-session-step-timeout ()
  "A switch the service never answers is given up, and the prompt goes out."
  (drover-opencode-test-with-session
    (let* ((drover-step-timeout 0.05)
           (done (drover-opencode-test-apply session '(:variant low)))
           (deadline (+ (float-time) 2)))
      (while (and (not (funcall done)) (< (float-time) deadline))
        (accept-process-output nil 0.02))
      (should (eql (funcall done) 1))
      (should (string-match-p "Timed out setting variant low" (car warnings)))
      ;; The late answer changes nothing more.
      (answer)
      (should (eql (funcall done) 1)))))

(ert-deftest drover-opencode-test-session-then-reported ()
  "An error of what follows the options is reported, not signaled from a callback."
  (drover-opencode-test-with-session
    (let ((calls 0))
      (drover-backend-call session :apply-options '(:variant low)
                           (lambda () (cl-incf calls) (error "Broken continuation")))
      (answer)
      (should (= calls 1))
      (should (string-match-p "Broken continuation" (car warnings))))))

(ert-deftest drover-opencode-test-requests-as-data ()
  "Another host reads a session's requests as data, and answers them without anything asking here."
  (drover-opencode-test-with-session
    (let ((replied nil) (requests nil) (outcomes nil)
          (form `((id . "form_1")
                  (metadata (kind . "question"))
                  (fields ((key . "q0") (type . "string") (title . "Which way?")
                           (options ((label . "Left") (value . "left")) ((label . "Right") (value . "right"))))
                          ((key . "q1") (type . "multiselect") (title . "What else?") (custom . t)
                           (options ((label . "A") (value . "a"))))))))
      (with-current-buffer buffer
        (setq-local opencode-pending-permissions
                    (list (list :id "per_1" :action "shell" :title "Shell command: ls" :why "rule \"ls *\": ls -la")))
        (setq-local opencode-pending-forms
                    (list (list :id "form_1" :form form :index 0 :answers (make-vector 2 nil)))))
      (cl-letf (((symbol-function 'opencode--sync-requests)
                 (lambda (callback) (funcall callback)))
                ((symbol-function 'opencode-permission-reply)
                 (lambda (permission decision &optional _message)
                   (push (list (plist-get permission :id) decision) replied))))
        (drover-backend-call session :requests (lambda (value) (setq requests value)))
        (should (equal (mapcar (lambda (request) (plist-get request :id)) requests) '("per_1" "form_1")))
        (should (equal (plist-get (car requests) :choices) '("once" "always" "reject")))
        (should (equal (plist-get (car requests) :title) "Shell command: ls"))
        (should (equal (plist-get (car requests) :detail) "rule \"ls *\": ls -la"))
        (let ((fields (plist-get (cadr requests) :fields)))
          (should (equal (mapcar (lambda (field) (plist-get field :options)) fields) '(("Left" "Right") ("A"))))
          (should-not (plist-get (car fields) :custom))
          (should (plist-get (cadr fields) :custom)))
        (cl-flet ((outcome (id answer)
                    (drover-backend-call session :answer id answer
                                         (lambda () (push 'done outcomes))
                                         (lambda (message) (push message outcomes)))))
          (outcome "per_1" '(:decision "always"))
          (should (equal replied '(("per_1" always))))
          (outcome "per_1" '(:decision "sudo"))
          (should (equal (car outcomes) "no such choice"))
          ;; Labels stand for values; typed text only where the field takes it.
          (outcome "form_1" '(:answer (("q0" . "Right") ("q1" . ["A" "Something else"]) ("q9" . "ignored"))))
          (should (equal (car (car (last posts))) "/api/session/ses_1/form/form_1/reply"))
          (should (equal (cdr (car (last posts))) '((answer (q0 . "right") (q1 . ["a" "Something else"])))))
          (answer)
          (should (eq (car outcomes) 'done))
          (should-not (with-current-buffer buffer (opencode-open-forms)))
          (outcome "form_1" '(:answer (("q0" . "Up"))))
          (should (equal (car outcomes) "no such request pending")))))))

(ert-deftest drover-opencode-test-requests-tell-question-bodies ()
  "A question's fields tell their header, their question and their Markdown body, bounded."
  (drover-opencode-test-with-session
    (let* ((requests nil)
           (huge (concat "## Why\n\n" (make-string 30000 ?x)))
           (form `((id . "form_1")
                   (metadata (kind . "question"))
                   (fields ((key . "q0") (type . "string") (title . "Way")
                            (description . "Which way should the fix go?")
                            (body . "\n## Context\n\nThe fix can go **left** or right.\n\n| Way | Cost |\n|---|---|\n| Left | low |\n")
                            (options ((label . "Left") (value . "left"))) (custom . t))
                           ((key . "q1") (type . "string") (title . "Notes") (description . "Anything else?")
                            (body . ,huge) (custom . t))
                           ((key . "q2") (type . "string") (description . "Which name?"))
                           ((key . "q3") (type . "string") (title . "Plain") (body . "  \n "))))))
      (with-current-buffer buffer
        (setq-local opencode-pending-permissions nil)
        (setq-local opencode-pending-forms
                    (list (list :id "form_1" :form form :index 0 :answers (make-vector 4 nil)))))
      (cl-letf (((symbol-function 'opencode--sync-requests)
                 (lambda (callback) (funcall callback))))
        (drover-backend-call session :requests (lambda (value) (setq requests value))))
      (pcase-let ((`(,way ,notes ,name ,plain) (plist-get (car requests) :fields)))
        (should (equal (plist-get way :title) "Way"))
        (should (equal (plist-get way :description) "Which way should the fix go?"))
        (should (equal (plist-get way :body)
                       "## Context\n\nThe fix can go **left** or right.\n\n| Way | Cost |\n|---|---|\n| Left | low |"))
        (should-not (plist-get way :body-cut))
        (should (equal (plist-get way :options) '("Left")))
        ;; A body past the bound is cut where drover takes it in, its whole length told.
        (should (length= (plist-get notes :body) (1+ drover-question-body-limit)))
        (should (string-suffix-p "x…" (plist-get notes :body)))
        (should (length= huge (plist-get notes :body-cut)))
        ;; Without a header, the question is the title, told once.
        (should (equal (plist-get name :title) "Which name?"))
        (should-not (plist-get name :description))
        (should-not (plist-get name :body))
        ;; A blank body is none.
        (should (equal (plist-get plain :title) "Plain"))
        (should-not (plist-get plain :body))
        (should-not (plist-get plain :body-cut))))))

(ert-deftest drover-opencode-test-session-opened-unseen ()
  "A session without a buffer is opened, undisplayed, to take options and prompts."
  (drover-opencode-test-with-session
    (remhash "ses_1" opencode-session-buffers)
    (let ((opened nil)
          (sent nil))
      (cl-letf (((symbol-function 'opencode-session-open-by-id)
                 (lambda (id &rest keys)
                   (push (cons id keys) opened)
                   (with-current-buffer buffer
                     (funcall (plist-get keys :callback) '((id . "ses_1"))))))
                ((symbol-function 'opencode-session-send)
                 (lambda (text &rest keys) (push (list (current-buffer) text keys) sent))))
        ;; Nothing to apply opens nothing.
        (should (eql (funcall (drover-opencode-test-apply session nil)) 1))
        (should-not opened)
        (let ((done (drover-opencode-test-apply session '(:variant low))))
          (should (equal (caar opened) "ses_1"))
          (should (plist-get (cdar opened) :no-display))
          (answer)
          (should (eql (funcall done) 1)))
        (drover-backend-call session :send "go" nil)
        (should (eq (car (car sent)) buffer))
        (should (equal (cadr (car sent)) "go"))
        (should (= (length opened) 2))
        ;; Opened later, from a process filter, a send that signals is reported.
        (let ((open-callback nil))
          (cl-letf (((symbol-function 'opencode-session-open-by-id)
                     (lambda (_id &rest keys) (setq open-callback (plist-get keys :callback))))
                    ((symbol-function 'opencode-session-send) (lambda (&rest _) (error "No service"))))
            (drover-backend-call session :send "go" nil)
            (with-current-buffer buffer
              (funcall open-callback '((id . "ses_1"))))
            (should (string-match-p "Title ses_1 did not take the prompt: No service" (car warnings)))))
        ;; A session that cannot be opened is reported, and the prompt still goes.
        (cl-letf (((symbol-function 'opencode-session-open-by-id)
                   (lambda (_id &rest keys)
                     (funcall (plist-get keys :else)
                              (opencode-error--make :method 'get :path "/api/session/ses_1"
                                                    :message "Gone")))))
          (should (eql (funcall (drover-opencode-test-apply session '(:variant low))) 1))
          (should (string-match-p "Could not open Title ses_1: .*Gone"
                                  (car warnings)))
          (drover-backend-call session :send "go" nil)
          (should (string-match-p "Title ses_1 did not take the prompt: .*Gone; it is in the kill ring"
                                  (car warnings))))))))

(ert-deftest drover-opencode-test-notice ()
  "A notice goes to an OpenCode session as a synthetic message resuming nothing: no prompt is sent."
  (drover-test-with-state
    (drover-opencode-test-with-session
      (let ((key '(opencode . "ses_1"))
            (sent nil))
        (cl-letf (((symbol-function 'opencode-session-send)
                   (lambda (text &rest _) (push text sent))))
          (drover-notice session "The user handed item 3 of this session's list off.")
          ;; A session of OpenCode knows its conversation from the start, its own: none waits for one.
          (should (equal (drover--conversation-key session) (drover-session-key session)))
          (should-not (drover--notices-waiting))
          ;; Through the service's endpoint: it starts no turn, and carries no metadata of a job.
          (should (equal posts
                         '(("/api/session/ses_1/synthetic"
                            (text . "The user handed item 3 of this session's list off.")
                            (description . "Notice from drover")
                            (delivery . "steer")
                            (resume . :false)))))
          (should-not (plist-get (cdr (car pending)) :buffer))
          (should-not sent)
          ;; Held while the service takes it: a prompt going meanwhile carries none.
          (should (plist-get (car (drover-notices-pending key)) :held))
          (drover-backend-call session :send "Next" nil)
          (should (equal sent '("Next")))
          (should (length= posts 1))
          ;; Taken, it is pending no more.
          (answer)
          (should-not (drover-notices-pending key))
          (should-not warnings)
          ;; One the service refuses is held no longer, and told of.
          (drover-notice session "A second fact.")
          (should (length= posts 2))
          (let ((request (pop pending)))
            (funcall (plist-get (cdr request) :else) (opencode-error--make :method 'post :message "down")))
          (should (string-match-p "was not told a notice, which goes again with its next prompt: .*down" (car warnings)))
          (should-not (plist-get (car (drover-notices-pending key)) :held))
          ;; Its next prompt has it posted again, rather than carry it.
          (drover-backend-call session :send "Again" nil)
          (should (equal (car sent) "Again"))
          (should (equal (alist-get 'text (cdr (car (last posts)))) "A second fact."))
          (should (length= posts 3))
          (answer)
          (should-not (drover-notices-pending key)))))))

(ert-deftest drover-opencode-test-check-and-send ()
  "A prompt runs the session's send checks and goes out literally with their metadata."
  (drover-opencode-test-with-session
    (let (checked sent)
      (cl-letf (((symbol-function 'opencode-check-send)
                 (lambda (request) (push (cons (current-buffer) request) checked)
                   '((thinkingLoss . "accept"))))
                ((symbol-function 'opencode-session-send)
                 (lambda (text &rest keys) (setq sent (list (current-buffer) text keys)))))
        (let ((token (drover-backend-call session :check "/not a command" nil)))
          (should (equal checked `((,buffer :kind prompt :text "/not a command"))))
          (should (equal token '(:metadata ((thinkingLoss . "accept")) :waits nil)))
          (should-not (drover-backend-call session :waits token))
          (drover-backend-call session :send "/not a command" token))
        (should (eq (car sent) buffer))
        (should (equal (cadr sent) "/not a command"))
        (should (plist-get (nth 2 sent) :show))
        (should (equal (plist-get (nth 2 sent) :metadata) '((thinkingLoss . "accept"))))
        ;; A token that is no metadata sends none.
        (drover-backend-call session :send "go" nil)
        (should-not (plist-get (nth 2 sent) :metadata))
        (drover-backend-call session :send "go" 'fake-token)
        (should-not (plist-get (nth 2 sent) :metadata))
        ;; A failure is reported, the prompt being in the kill ring.
        (funcall (plist-get (nth 2 sent) :else)
                 (opencode-error--make :status 409 :method 'post :path "/api/session/ses_1/prompt"
                                       :message "Busy"))
        (should (string-match-p "\\*opencode session\\* did not take the prompt: .*Busy; it is in the kill ring"
                                (car warnings)))
        ;; A send that signals is reported too.
        (cl-letf (((symbol-function 'opencode-session-send) (lambda (&rest _) (error "No service"))))
          (drover-backend-call session :send "go" nil)
          (should (string-match-p "did not take the prompt: No service" (car warnings))))
        ;; Cancelled or discarding checks say so.
        (cl-letf (((symbol-function 'opencode-check-send) (lambda (_) 'cancel)))
          (should (eq (drover-backend-call session :check "go" nil) 'cancel)))
        (cl-letf (((symbol-function 'opencode-check-send) (lambda (_) 'discard)))
          (should (eq (drover-backend-call session :check "go" nil) 'discard)))
        ;; A prompt the checks send to wait on a request says so in its token.
        (cl-letf (((symbol-function 'opencode-check-send)
                   (lambda (_) (setq opencode-send-waits t) nil)))
          (let ((token (drover-backend-call session :check "go" nil)))
            (should (equal token '(:metadata nil :waits t)))
            (should (drover-backend-call session :waits token))
            (should-not opencode-send-waits)))
        ;; Without a buffer, no check runs.
        (remhash "ses_1" opencode-session-buffers)
        (setq checked nil)
        (should-not (drover-backend-call session :check "go" nil))
        (should-not checked)))))

(ert-deftest drover-opencode-test-send-restore-refused ()
  "A prompt to an archived session the service will not restore says so, not that it was refused.
opencode.el restores the session before sending, a PATCH whose error
the send's ELSE gets: nothing was sent."
  (drover-opencode-test-with-session
    (let (sent)
      (cl-letf (((symbol-function 'opencode-session-send)
                 (lambda (text &rest keys) (setq sent (list text keys)))))
        (drover-backend-call session :send "go" nil)
        (funcall (plist-get (nth 1 sent) :else)
                 (opencode-error--make :status 409 :method 'patch :path "/api/session/ses_1"
                                       :message "Session is busy"))
        (should (equal (car warnings)
                       (concat "Could not restore Title ses_1 from the archive: PATCH /api/session/ses_1 "
                               "failed (HTTP 409): Session is busy; it is in the kill ring")))
        ;; The prompt itself refused is the buffer's not taking it.
        (funcall (plist-get (nth 1 sent) :else)
                 (opencode-error--make :status 400 :method 'post :path "/api/session/ses_1/prompt"
                                       :message "Bad"))
        (should (string-match-p "\\*opencode session\\* did not take the prompt: .*Bad; it is in the kill ring"
                                (car warnings)))
        ;; Not an error of a request: the prompt not taken.
        (funcall (plist-get (nth 1 sent) :else) "Gone")
        (should (string-match-p "did not take the prompt: Gone" (car warnings)))))))

(ert-deftest drover-opencode-test-scheduled-prompt-opens-session ()
  "A scheduled prompt to a session without a buffer opens it unseen, as archiving closed it.
A restore the service refuses, or a session that does not open, sends
nothing, which ELSE is told."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1"))
          (buffer (generate-new-buffer " *opencode reopened*"))
          (opened nil)
          (sent nil)
          (answer nil)
          outcome)
      (unwind-protect
          (cl-letf (((symbol-function 'opencode-session-open-by-id)
                     (lambda (id &rest keys)
                       (push (cons id keys) opened)
                       (puthash id buffer opencode-session-buffers)
                       (with-current-buffer buffer
                         (funcall (plist-get keys :callback) `((id . ,id))))))
                    ((symbol-function 'opencode-session-send)
                     (lambda (text &rest keys)
                       (push (list (current-buffer) text) sent)
                       (funcall (if answer (plist-get keys :else) (plist-get keys :then)) answer))))
            (cl-flet ((submit ()
                        (setq outcome nil)
                        (drover-opencode--submit session "later"
                                                 (lambda () (setq outcome 'sent))
                                                 (lambda (&rest arguments) (setq outcome arguments)))))
              (should-not (drover-opencode--buffer session))
              (submit)
              (should (eq outcome 'sent))
              (should (equal (caar opened) "ses_1"))
              (should (plist-get (cdar opened) :no-display))
              (should (equal (car sent) (list buffer "later")))
              ;; Its buffer open, it is used as it is.
              (submit)
              (should (eq outcome 'sent))
              (should (= (length opened) 1))
              ;; A refused restore: nothing sent, for sure, and it may do later.
              (setq answer (opencode-error--make :status 409 :tag "SessionBusyError" :method 'patch
                                                 :path "/api/session/ses_1" :message "Session is busy"))
              (submit)
              (should (equal outcome
                             (list (concat "Could not restore Title ses_1 from the archive: PATCH "
                                           "/api/session/ses_1 failed (HTTP 409): Session is busy")
                                   t)))
              ;; What each failure of the service tells of the prompt.
              (pcase-dolist (`(,fact . ,keys)
                             '((nil :method post :message "no connection to 127.0.0.1:28894 within 5 s")
                               (nil :method post :status 500 :message "Broken")
                               (t :method patch :message "no connection to 127.0.0.1:28894 within 5 s")
                               (t :method patch :status 500 :message "Broken")
                               (t :method post :status 429 :message "Later")
                               (t :method post :status 401 :message "Wrong password")
                               (t :method post :status 404 :tag "LocationNotFoundError" :message "No directory")
                               (refused :method post :status 404 :tag "SessionNotFoundError" :message "No session")
                               (refused :method post :status 409 :tag "ConflictError" :message "Closed")
                               (refused :method patch :status 409 :tag "ConflictError" :message "Closed")))
                (setq answer (apply #'opencode-error--make :path "/api/session/ses_1" keys))
                (submit)
                (should (string-search (plist-get keys :message) (car outcome)))
                (should (eq (cadr outcome) fact)))
              ;; A session that does not open.
              (remhash "ses_1" opencode-session-buffers)
              (cl-letf (((symbol-function 'opencode-session-open-by-id)
                         (lambda (_id &rest keys)
                           (funcall (plist-get keys :else)
                                    (opencode-error--make :method 'get :path "/api/session/ses_1"
                                                          :message "Gone")))))
                (submit))
              (should (string-match-p "Gone" (car outcome)))
              (should (eq (cadr outcome) t))))
        (kill-buffer buffer)))))

(ert-deftest drover-opencode-test-checks-the-switched-turn ()
  "A running session's checks run before any switch, for the agent and model it switches to."
  (drover-opencode-test-with-session
    (let (checked)
      (cl-letf (((symbol-function 'opencode-check-send)
                 (lambda (request) (push request checked) nil)))
        (cl-flet ((check (options)
                    (drover-backend-call session :check "go" options)
                    (pop checked)))
          ;; Nothing chosen: the turn as it stands.
          (should (equal (check nil) '(:kind prompt :text "go")))
          ;; The plan agent brings its pin, and a picked variant applies to it.
          (should (equal (check '(:agent "plan"))
                         '(:kind prompt :text "go" :agent "plan"
                                 :model ((id . "gpt-6.1-sol-fast") (providerID . "openai")
                                         (variant . "high")))))
          (should (equal (plist-get (check '(:agent "plan" :variant low)) :model)
                         '((id . "gpt-6.1-sol-fast") (providerID . "openai") (variant . "low"))))
          ;; The current agent is no switch; a variant alone applies to the session's model.
          (should (equal (check '(:agent "build" :variant low))
                         '(:kind prompt :text "go"
                                 :model ((id . "gpt-5.5") (providerID . "openai") (variant . "low")))))
          ;; A model chosen is the model checked.
          (should (equal (check (list :model (drover-opencode-fixtures-model "anthropic" "claude-opus-5-5")))
                         '(:kind prompt :text "go"
                                 :model ((id . "claude-opus-5-5") (providerID . "anthropic")))))
          ;; The model it runs already is no switch.
          (should (equal (check (list :model (drover-opencode-fixtures-model "openai" "gpt-5.5")))
                         '(:kind prompt :text "go")))
          ;; Neither is an agent the session cannot run.
          (should (equal (check '(:agent "general")) '(:kind prompt :text "go")))
          (should-not posts))))))

(ert-deftest drover-opencode-test-session-current-options ()
  "A running session shows its model, and its variant or the model's default."
  (drover-opencode-test-with-session
    (cl-letf (((symbol-function 'opencode-model-info)
               (lambda (ref &optional _directory)
                 (drover-opencode-fixtures-model-info (alist-get 'providerID ref) (alist-get 'id ref))))
              ((symbol-function 'opencode-catalog)
               (lambda (kind &optional _directory)
                 (and (eq kind 'provider) drover-opencode-fixtures-providers)))
              ((symbol-function 'opencode-state-get)
               (lambda (id)
                 (seq-find (lambda (entry) (equal (plist-get entry :id) id))
                           drover-opencode-test-entries))))
      (let ((options (drover-backend-call session :options)))
        (should (equal (drover-model-label (plist-get options :model)) "OpenAI: GPT-5.5"))
        (should (eq (plist-get options :variant) 'medium)))
      (with-current-buffer buffer
        (setq opencode-session-model '((id . "gpt-5.5") (providerID . "openai") (variant . "xhigh"))))
      (should (eq (plist-get (drover-backend-call session :options) :variant) 'xhigh))
      (with-current-buffer buffer
        (setq opencode-session-model '((id . "retired") (providerID . "openai"))))
      (let ((options (drover-backend-call session :options)))
        (should (equal (drover-model-id (plist-get options :model)) "retired"))
        (should-not (plist-get options :variant)))
      (with-current-buffer buffer
        (setq opencode-session-model nil))
      (should-not (drover-backend-call session :options))
      ;; Without a buffer, the registry tells.
      (remhash "ses_1" opencode-session-buffers)
      (should-not (drover-backend-call session :options))
      (setq drover-opencode-test-entries
            (list (drover-opencode-test-entry "ses_1" :model '((id . "claude-opus-5-5")
                                                              (providerID . "anthropic")))))
      (let ((options (drover-backend-call session :options)))
        (should (equal (drover-model-label (plist-get options :model)) "Anthropic: Claude Opus 5.5"))
        (should (eq (plist-get options :variant) 'medium))))))

;;;; Prompt operations: new sessions

(defmacro drover-opencode-test-with-creation (&rest body)
  "Run BODY with new sessions created in `new-buffer', recorded in `created'.
`opencode-session-create' records its keys in `created', then calls back
in `new-buffer', a session buffer of ses_new; `warnings' collects the
warnings of drover, newest first, `results' what THEN and ELSE got, as
\(then SESSION) and (else MESSAGE)."
  (declare (indent 0) (debug t))
  `(drover-opencode-test-with nil
     (let ((new-buffer (generate-new-buffer " *new opencode session*"))
           created warnings results)
       (unwind-protect
           (cl-letf (((symbol-function 'opencode-catalog-fetch)
                      (lambda (_kind callback &optional _directory _else)
                        (funcall callback drover-opencode-fixtures-agents)))
                     ((symbol-function 'opencode-primary-agents)
                      #'drover-opencode-fixtures-primary-agents)
                     ((symbol-function 'opencode-default-agent)
                      (lambda (&optional _directory) "build"))
                     ((symbol-function 'opencode-session-create)
                      (lambda (&rest keys)
                        (setq created keys)
                        (with-current-buffer new-buffer
                          (setq-local opencode-session-id "ses_new"
                                      default-directory (plist-get keys :directory))
                          (funcall (plist-get keys :callback)
                                   `((id . "ses_new") (title . ,(plist-get keys :title)))))))
                     ((symbol-function 'drover-warn)
                      (lambda (format-string &rest args)
                        (push (apply #'format format-string args) warnings))))
             (cl-flet ((create (options &optional directory)
                         (setq created nil)
                         (funcall (drover-backend-property 'opencode :create)
                                  (or directory temporary-file-directory) 'opencode options
                                  (lambda (session) (push (list 'then session) results))
                                  (lambda (message) (push (list 'else message) results)))))
               ,@body))
         (kill-buffer new-buffer)))))

(ert-deftest drover-opencode-test-new-session-starts-on-pin ()
  "A new session starts as the chosen agent; opencode.el picks the model it pins."
  (drover-opencode-test-with-creation
    (let ((defaults (drover-opencode-fixtures-defaults "build")))
      (create (list :agent "plan" :title "Task" :defaults defaults))
      (should (equal (plist-get created :directory) temporary-file-directory))
      (should (equal (plist-get created :title) "Task"))
      ;; Displayed, unless hidden, as for another host.
      (should-not (plist-get created :no-display))
      (should (equal (plist-get created :agent) "plan"))
      ;; `opencode-session-create' starts on the agent's pin itself.
      (should-not (plist-get created :model))
      ;; THEN gets the new session, as soon as its buffer exists.
      (let ((session (cadr (car results))))
        (should (eq (car (car results)) 'then))
        (should (eq (drover-session-backend session) 'opencode))
        (should (equal (drover-session-id session) "ses_new"))
        (should (equal (drover-session-engine-key session) '(opencode . "ses_new")))
        (should (equal (drover-session-title session) "Task"))
        (should (equal (drover-session-directory session) temporary-file-directory))
        (puthash "ses_new" new-buffer opencode-session-buffers)
        (should (eq (drover-session-buffer session) new-buffer)))
      (create (list :agent "plan" :defaults defaults :hidden t))
      (should (eq (plist-get created :no-display) t))
      ;; A picked variant applies to the pin.
      (create (list :agent "plan" :variant 'low :defaults defaults))
      (should (equal (plist-get created :model)
                     '((id . "gpt-6.1-sol-fast") (providerID . "openai") (variant . "low"))))
      ;; A picked model leaves the variant to its provider unless one is picked.
      (create (list :agent "plan" :defaults defaults
                    :model (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))
      (should (equal (plist-get created :model) '((id . "gpt-5.5") (providerID . "openai"))))
      (create (list :defaults defaults :variant 'high
                    :model (drover-opencode-fixtures-catalog-model defaults "openai" "gpt-5.5")))
      (should (equal (plist-get created :model)
                     '((id . "gpt-5.5") (providerID . "openai") (variant . "high"))))
      ;; An unknown agent is reported and the default one, pinning nothing, starts,
      ;; named so that its reminder is stored before the first prompt.
      (create (list :agent "missing" :defaults defaults))
      (should (equal (plist-get created :agent) "build"))
      (should-not (plist-get created :model))
      (should (string-match-p "no primary OpenCode agent missing; starting its default one"
                              (car warnings)))
      ;; An empty agent or title is none.
      (setq warnings nil)
      (create (list :agent "" :title "" :defaults defaults))
      (should (equal (plist-get created :agent) "build"))
      (should-not (plist-get created :title))
      (should-not warnings)
      ;; A variant alone, without a pin, applies to the model the defaults resolve.
      (create (list :variant 'low :defaults defaults))
      (should (equal (plist-get created :model)
                     '((id . "big-pickle") (providerID . "opencode") (variant . "low"))))
      ;; Before the defaults arrive, a variant alone has no model to apply to.
      (create (list :variant 'low))
      (should-not (plist-get created :model)))
    ;; A picked variant applies to the pin of the default agent too.
    (cl-letf (((symbol-function 'opencode-default-agent) (lambda (&optional _directory) "plan")))
      (create (list :variant 'low :defaults (drover-opencode-fixtures-defaults "plan"))))
    (should (equal (plist-get created :agent) "plan"))
    (should (equal (plist-get created :model)
                   '((id . "gpt-6.1-sol-fast") (providerID . "openai") (variant . "low"))))
    (should (cl-every (lambda (result) (eq (car result) 'then)) results))))

(ert-deftest drover-opencode-test-new-session-failures ()
  "A creation refused, signaling or too long goes to ELSE, once."
  (drover-opencode-test-with-creation
    (cl-letf (((symbol-function 'opencode-session-create)
               (lambda (&rest keys)
                 (funcall (plist-get keys :else)
                          (opencode-error--make :status 500 :method 'post :path "/api/session"
                                                :message "refused")))))
      (create nil)
      (should (equal (car results) '(else "POST /api/session failed (HTTP 500): refused"))))
    (cl-letf (((symbol-function 'opencode-session-create) (lambda (&rest _) (error "No service"))))
      (setq results nil)
      (create nil)
      (should (equal results '((else "No service")))))
    (cl-letf (((symbol-function 'opencode-catalog-fetch) (lambda (&rest _) (error "No service"))))
      (setq results nil)
      (create nil)
      (should (equal results '((else "No service")))))
    ;; Nor does it signal once the catalog arrives, from a process filter.
    (let ((catalog-callback nil))
      (cl-letf (((symbol-function 'opencode-catalog-fetch)
                 (lambda (_kind callback &optional _directory _else) (setq catalog-callback callback)))
                ((symbol-function 'opencode-session-create) (lambda (&rest _) (error "No service"))))
        (setq results nil)
        (create nil)
        (should-not results)
        (funcall catalog-callback drover-opencode-fixtures-agents)
        (should (equal results '((else "No service"))))))
    ;; A session that never comes times out; coming late, it is ignored.
    (let ((drover-opencode-timeout 0.05)
          (late nil))
      (cl-letf (((symbol-function 'opencode-session-create)
                 (lambda (&rest keys) (setq late (plist-get keys :callback)))))
        (setq results nil)
        (create nil)
        (should-not results)
        (let ((deadline (+ (float-time) 2)))
          (while (and (not results) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal results '((else "Timed out waiting for the new OpenCode session"))))
        (with-current-buffer new-buffer
          (setq-local opencode-session-id "ses_new")
          (funcall late '((id . "ses_new"))))
        (should (= (length results) 1))))
    ;; An error of THEN is reported briefly, not signaled from the callback.
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest arguments) (push (apply #'format-message format arguments) messages))))
        (funcall (drover-backend-property 'opencode :create) temporary-file-directory 'opencode nil
                 (lambda (_) (error "Broken continuation"))
                 (lambda (_) (ert-fail "ELSE called"))))
      (should (equal messages '("Drover OpenCode session start: error: Broken continuation"))))
    ;; The backend starts OpenCode sessions only.
    (setq results nil created nil)
    (funcall (drover-backend-property 'opencode :create) temporary-file-directory 'codex nil
             (lambda (session) (push (list 'then session) results))
             (lambda (message) (push (list 'else message) results)))
    ;; The engine's label, whichever engines are registered.
    (should (equal results `((else ,(format "OpenCode sessions run OpenCode, not %s"
                                             (drover-engine-label 'codex))))))
    (should-not created)))

(ert-deftest drover-opencode-test-new-session-does-not-wait ()
  "Creating a session waits for nothing: the agent catalog arrives later."
  (drover-opencode-test-with-creation
    (let ((catalog-callback nil))
      (cl-letf (((symbol-function 'opencode-catalog-fetch)
                 (lambda (_kind callback &optional _directory _else) (setq catalog-callback callback))))
        (create '(:agent "plan"))
        (should catalog-callback)
        (should-not created)
        (should-not results)
        (funcall catalog-callback drover-opencode-fixtures-agents)
        (should (equal (plist-get created :agent) "plan"))
        (should (eq (car (car results)) 'then))))
    ;; An agent catalog that never comes leaves the agent unchecked.
    (let ((drover-opencode-timeout 0.05))
      (cl-letf (((symbol-function 'opencode-catalog-fetch) #'ignore))
        (setq results nil)
        (create '(:agent "missing"))
        (should-not created)
        (let ((deadline (+ (float-time) 2)))
          (while (and (not created) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (equal (plist-get created :agent) "missing"))
        (should (eq (car (car results)) 'then))
        (should-not warnings)))
    ;; Without a catalog, no agent is named: opencode.el chooses.
    (let ((drover-opencode-timeout 0.05))
      (cl-letf (((symbol-function 'opencode-catalog-fetch)
                 (lambda (_kind callback &optional _directory _else) (funcall callback nil))))
        (create nil)
        (should (plist-member created :agent))
        (should-not (plist-get created :agent))))))

;;;; Conversations by identifier, and prompts sent later

(ert-deftest drover-opencode-test-conversation-directory ()
  "The engine finds where a session runs from the service, or tells it has none."
  (drover-opencode-test-with nil
    (should (eq (drover-engine-property 'opencode :directory) #'drover-opencode--directory))
    (let (found failed)
      (drover-opencode--directory "ses_1" (lambda (directory) (setq found directory)) #'ignore)
      (should (equal (car drover-opencode-test-calls) '(opencode-session-fetch "ses_1" nil)))
      (funcall drover-opencode-test-fetched '((id . "ses_1") (location (directory . "/work/drover"))))
      (should (equal found "/work/drover/"))
      (drover-opencode--directory "ses_2" #'ignore (lambda (message) (setq failed message)))
      (funcall drover-opencode-test-fetched '((id . "ses_2")))
      (should (string-match-p "tells no directory" failed))
      (cl-letf (((symbol-function 'opencode-session-fetch)
                 (lambda (_id _callback &optional _directory else) (funcall else "HTTP 404")))
                ((symbol-function 'opencode-error-describe) #'identity))
        (drover-opencode--directory "ses_gone" #'ignore (lambda (message) (setq failed message))))
      (should (equal failed "No OpenCode session ses_gone: HTTP 404")))))

(ert-deftest drover-opencode-test-resume-by-id ()
  "opencode.el resumes a conversation by identifier, in the selected window, its buffer told once loaded."
  (drover-opencode-test-with nil
    (should (memq 'opencode (drover-resumer-front-ends 'opencode)))
    (should (drover-resumer-property 'opencode 'opencode :by-id))
    (should (drover-resumer-property 'opencode 'opencode :async))
    (let (opened got reported)
      (cl-letf (((symbol-function 'opencode-session-open-by-id)
                 (lambda (id &rest keys) (setq opened (cons id keys))))
                ((symbol-function 'opencode-error-describe) #'identity)
                ((symbol-function 'opencode-report-error) (lambda (text) (setq reported text))))
        (with-temp-buffer
          (drover-resume-with 'opencode 'opencode "ses_1" nil (lambda (buffer) (setq got buffer)))
          (should (equal (car opened) "ses_1"))
          (should (equal (plist-get (cdr opened) :other-window) nil))
          (funcall (plist-get (cdr opened) :callback) '((id . "ses_1")))
          (should (eq got (current-buffer))))
        ;; Without ELSE, a failure is reported.
        (drover-opencode-resume "ses_gone" nil)
        (funcall (plist-get (cdr opened) :else) "HTTP 404")
        (should (equal reported "No OpenCode session ses_gone: HTTP 404"))))))

(ert-deftest drover-opencode-test-scheduled-prompt ()
  "A scheduled prompt goes out literally and shown, respecting `drover-opencode-accept-thinking-loss'."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (let ((session (drover-opencode-test-session "ses_1"))
          (ready nil))
      (should (equal (drover-opencode--blocker session) "the session has no buffer"))
      (with-temp-buffer
        (puthash "ses_1" (current-buffer) opencode-session-buffers)
        (cl-letf (((symbol-function 'opencode-session-ready-p) (lambda () ready)))
          (should (equal (drover-opencode--blocker session)
                         "the session is not loaded or not connected to OpenCode"))
          (setq ready t)
          (should-not (drover-opencode--blocker session)))
        (dolist (accept '(nil t))
          (let ((drover-opencode-accept-thinking-loss accept))
            (dolist (success '(t nil))
              (let (outcome)
                (cl-letf (((symbol-function 'opencode-session-send)
                           (lambda (text &rest arguments)
                             (should (equal text "/literal prompt"))
                             (should (plist-get arguments :show))
                             (should (eq (plist-get arguments :accept-thinking-loss) accept))
                             ;; Code deciding for the user tells a submitted prompt from one typed.
                             (should (equal (plist-get arguments :metadata) '((drover . ((submitted . t))))))
                             (if success
                                 (funcall (plist-get arguments :then) nil)
                               (funcall (plist-get arguments :else) "Connection lost"))))
                          ((symbol-function 'opencode-error-describe) #'identity)
                          ((symbol-function 'y-or-n-p) (lambda (&rest _) (ert-fail "Never asks"))))
                  (drover-opencode--submit session "/literal prompt"
                                           (lambda () (setq outcome 'sent))
                                           (lambda (message) (setq outcome message))))
                (should (equal outcome (if success 'sent "Connection lost")))))))))
    (cl-letf (((symbol-function 'opencode-state-ready-p) #'always))
      (should (funcall (drover-backend-property 'opencode :ready))))))

(ert-deftest drover-opencode-test-goal-thinking-policy ()
  "Goal commands use the unattended policy without opening a consent prompt."
  (drover-opencode-test-with-session
    (dolist (accept '(t nil))
      (let ((drover-opencode-accept-thinking-loss accept)
            sent)
        (cl-letf (((symbol-function 'opencode-session-command)
                   (lambda (name arguments &rest options)
                     (should (equal name "goal"))
                     (should (equal arguments "finish the task"))
                     (should (eq (plist-get options :accept-thinking-loss) accept))
                     (funcall (plist-get options :then) nil)))
                  ((symbol-function 'y-or-n-p)
                   (lambda (&rest _) (ert-fail "No unattended consent prompt"))))
          (drover-opencode--goal-command session 'set "finish the task"
                                         (lambda () (setq sent t))
                                         (lambda (message) (ert-fail message)))
          (should sent))))))

;;;; Prompts that begin with a command

(defmacro drover-opencode-test-with-commands (&rest body)
  "Run BODY over a running session whose service offers the commands review and threads.
`commands' collects the commands run, each (NAME ARGUMENTS . KEYS) as
`opencode-session-command' gets them, and `sent' the prompts sent as
text, each (TEXT . KEYS), newest first; `catalog' is what the service
answers of its commands, an `opencode-error' when it fails."
  (declare (indent 0) (debug t))
  `(drover-opencode-test-with-session
     (let ((commands nil)
           (sent nil)
           (catalog '(((name . "review") (description . "Review the changes"))
                      ((name . "threads") (description . "List the items")))))
       (cl-letf (((symbol-function 'opencode-catalog-fetch)
                  (lambda (kind callback &optional _directory else)
                    (should (eq kind 'command))
                    (should (eq (current-buffer) buffer))
                    (if (opencode-error-p catalog)
                        (funcall else catalog)
                      (funcall callback catalog))))
                 ((symbol-function 'opencode-catalog)
                  (lambda (kind &optional _directory) (and (eq kind 'command) (listp catalog) catalog)))
                 ((symbol-function 'opencode-session-command)
                  (lambda (name arguments &rest keys) (push (cons name (cons arguments keys)) commands)))
                 ((symbol-function 'opencode-session-send)
                  (lambda (text &rest keys) (push (cons text keys) sent))))
         ,@body))))

(ert-deftest drover-opencode-test-command-sent ()
  "A prompt that begins with a command of the session's service runs it, as its buffer does."
  (drover-opencode-test-with-commands
    ;; Sent, as from drover's prompt: the command, with the metadata of the checks.
    (drover-backend-call session :send "/review HEAD~1" '(:metadata ((cache . "warm"))))
    (should-not sent)
    (pcase-let ((`((,name ,arguments . ,keys)) commands))
      (should (equal (list name arguments) '("review" "HEAD~1")))
      (should (equal (plist-get keys :metadata) '((cache . "warm"))))
      (should-not (plist-get keys :accept-thinking-loss))
      ;; Shown once delivered, as a command of another client: no region of a buffer.
      (should-not (plist-get keys :region))
      ;; Refused by the service: told as a prompt's failure.
      (funcall (plist-get keys :else) (opencode-error--make :method 'post :message "no such command"))
      (should (string-match-p "did not take the prompt: .*no such command; it is in the kill ring"
                              (car warnings))))
    ;; Its arguments are all that follows its name.
    (drover-backend-call session :send "/threads\n\nOnly the open ones" nil)
    (should (equal (seq-take (car commands) 2) '("threads" "Only the open ones")))
    ;; A command takes no attachment: said, and the command goes.
    (setq warnings nil)
    (drover-backend-call session :send "/review" nil '((:file ((uri . "file:///tmp/a")))))
    (should (equal (seq-take (car commands) 2) '("review" "")))
    (should (equal warnings '("1 attachment did not go to Title ses_1: /review is a command, which takes none")))
    ;; A name the service does not offer, a path, a line /handoff: the text, as before.
    (setq commands nil)
    (dolist (text '("/nosuch thing" "/usr/bin/env is missing" "/handoff" "Plain words"))
      (drover-backend-call session :send text nil)
      (should (equal (car (car sent)) text))
      (should (plist-get (cdr (car sent)) :show)))
    (should-not commands)
    ;; A service that does not tell its commands gets the text.
    (setq catalog (opencode-error--make :method 'get :message "down"))
    (drover-backend-call session :send "/review HEAD" nil)
    (should (equal (car (car sent)) "/review HEAD"))
    (should-not commands)))

(ert-deftest drover-opencode-test-command-submitted ()
  "A prompt submitted that begins with a command runs it: scheduled, an agent's, another host's."
  (drover-opencode-test-with-commands
    (dolist (accept '(nil t))
      (let ((drover-opencode-accept-thinking-loss accept)
            (outcome nil))
        (setq commands nil)
        (drover-backend-call session :submit "/review HEAD"
                             (lambda () (push 'taken outcome))
                             (lambda (why &rest more) (push (cons why more) outcome)))
        (pcase-let ((`((,name ,arguments . ,keys)) commands))
          (should (equal (list name arguments) '("review" "HEAD")))
          ;; Code deciding for the user tells a command submitted from one typed.
          (should (equal (plist-get keys :metadata) '((drover . ((submitted . t))))))
          (should (eq (plist-get keys :accept-thinking-loss) accept))
          (should-not outcome)
          (funcall (plist-get keys :then) nil)
          (should (equal outcome '(taken)))
          ;; Settled once.
          (funcall (plist-get keys :else) (opencode-error--make :method 'post :message "late"))
          (should (equal outcome '(taken))))))
    ;; Refused: ELSE, with why; a refused restore tells nothing was sent.
    (let ((outcome nil))
      (drover-backend-call session :submit "/review HEAD" #'ignore
                           (lambda (why &rest more) (setq outcome (cons why more))))
      (funcall (plist-get (cddr (car commands)) :else) (opencode-error--make :method 'post :message "no such command"))
      (should (string-match-p "no such command" (car outcome)))
      (should-not (cadr outcome))
      (drover-backend-call session :submit "/review HEAD" #'ignore
                           (lambda (why &rest more) (setq outcome (cons why more))))
      (funcall (plist-get (cddr (car commands)) :else) (opencode-error--make :method 'patch :message "gone"))
      (should (string-match-p "Could not restore" (car outcome)))
      (should (cadr outcome)))
    ;; No command of the service: submitted as text.
    (drover-backend-call session :submit "/nosuch thing" #'ignore #'ignore)
    (should (equal (car (car sent)) "/nosuch thing"))))

(ert-deftest drover-opencode-test-submitted-run ()
  "A scheduled prompt and command carry the run they are of, by which the service's record tells them."
  (drover-opencode-test-with-commands
    (let ((metadata '((drover . ((run . "run-1") (submitted . t))))))
      (dolist (text '("/review HEAD" "Plain words"))
        (drover-backend-call session :submit (propertize text 'drover-run "run-1") #'ignore #'ignore))
      (should (equal (plist-get (cddr (car commands)) :metadata) metadata))
      (should (equal (plist-get (cdr (car sent)) :metadata) metadata))
      (should-not (text-properties-at 0 (alist-get 'run (alist-get 'drover (plist-get (cdr (car sent)) :metadata)))))
      ;; The next prompt is of no run.
      (drover-backend-call session :submit "Plain words" #'ignore #'ignore)
      (should (equal (plist-get (cdr (car sent)) :metadata) '((drover . ((submitted . t)))))))))

(defmacro drover-opencode-test-with-records (inbox pages &rest body)
  "Run BODY, the service answering INBOX and the PAGES of a session's prompts.
Each is a list of records, the newest first, or an `opencode-error'.
`asked' collects (PATH . QUERY), oldest first, and `received' asks the
engine for a prompt, returning its answer."
  (declare (indent 2) (debug t))
  `(let ((asked nil)
         (pages ,pages))
     (cl-letf (((symbol-function 'opencode-request)
                (lambda (method path &rest keys)
                  (should (eq method 'get))
                  (should (equal (plist-get keys :directory) "/work/"))
                  (setq asked (append asked (list (cons path (plist-get keys :query)))))
                  (let ((answer (if (string-suffix-p "/inbox" path) ,inbox (pop pages))))
                    (if (opencode-error-p answer)
                        (funcall (plist-get keys :else) answer)
                      (funcall (plist-get keys :then)
                               `((data . ,answer) (cursor . ,(and pages '((next . "older")))))))))))
       (cl-flet ((received (&rest query)
                   (let ((answers nil))
                     (funcall (drover-engine-property 'opencode :received)
                              (append query '(:id "ses_1" :directory "/work/" :text "Check" :since 1000.0))
                              (lambda (&rest answer) (push answer answers)))
                     (should (length= answers 1))
                     (car answers))))
         ,@body))))

(ert-deftest drover-opencode-test-received ()
  "A prompt is found in the session's inbox, then among the prompts it took since it began to go."
  (cl-flet ((message (time text &optional run)
              `((type . "user") (time . ((created . ,(* 1000 time)))) (text . ,text)
                ,@(and run `((metadata . ((drover . ((submitted . t) (run . ,run)))))))))
            (waiting (time text &optional run)
              `((type . "user") (time . ((created . ,(* 1000 time))))
                (payload . ((text . ,text)
                            ,@(and run `((metadata . ((drover . ((submitted . t) (run . ,run))))))))))))
    ;; Not taken yet, as the agent works.
    (drover-opencode-test-with-records (list '((type . "compaction") (payload)) (waiting 1005 "Check" "run-1")) nil
      (should (equal (received :backend 'opencode :run "run-1") '(received 1005.0)))
      (should (equal asked '(("/api/session/ses_1/inbox")))))
    ;; By its run alone: the same text another run sent is not it.
    (drover-opencode-test-with-records nil
        (list (list (message 1020 "Check" "run-2") (message 1010 "What /review expands to" "run-1")))
      (should (equal (received :backend 'opencode :run "run-1") '(received 1010.0)))
      (should (equal (mapcar #'car asked) '("/api/session/ses_1/inbox" "/api/session/ses_1/message"))))
    (drover-opencode-test-with-records nil (list (list (message 1020 "Check" "run-2") (message 1010 "Check")))
      (should (equal (received :backend 'opencode :run "run-1") '(absent))))
    ;; Page after page, until what came before it began to go.
    (drover-opencode-test-with-records nil
        (list (list (message 1050 "Later")) (list (message 1040 "Again")) (list (message 990 "Check" "run-1"))
              (list (message 980 "Older")))
      (should (equal (received :backend 'opencode :run "run-1") '(absent)))
      (should (equal (mapcar (lambda (request) (alist-get 'cursor (cdr request))) asked) '(nil nil "older" "older")))
      ;; A cursor holds the order: the service takes it alone.
      (should (equal (mapcar (lambda (request) (alist-get 'order (cdr request))) asked) '(nil "desc" nil nil)))
      (should (length= pages 1)))
    ;; Sent by another front end, or with no run: by its text.
    (drover-opencode-test-with-records nil (list (list (message 1010 "Check\n\nThe ticket changed.")))
      (should (equal (received :backend 'agent-shell :run "run-1") '(received 1010.0))))
    (let ((opening "A reply came in the thread you watch, which you should read before anything else: "))
      (drover-opencode-test-with-records nil (list (list (message 1010 (concat opening "two"))))
        (should (eq (car (received :backend 'agent-shell :text (concat opening "one"))) 'untold))))
    ;; The session deleted; the service away, at either request, or without this route.
    (dolist (case `((gone :status 404 :tag "SessionNotFoundError" :message "No session")
                    (nil :status 404 :message "Not found")
                    (nil :message "no connection to 127.0.0.1:28894 within 5 s")))
      (let ((failure (apply #'opencode-error--make :method 'get :path "/api/session/ses_1/inbox" (cdr case))))
        (drover-opencode-test-with-records failure nil
          (should (eq (car (received :backend 'opencode :run "run-1")) (car case))))
        (drover-opencode-test-with-records nil (list failure)
          (should (eq (car (received :backend 'opencode :run "run-1")) (car case))))))))

(ert-deftest drover-opencode-test-switch-lost ()
  "An option the service did not answer is told as lost, unlike one it refused."
  (with-temp-buffer
    (let ((told nil))
      (pcase-dolist (`(,failure . ,keys) '((lost :message "no connection to 127.0.0.1:28894 within 5 s")
                                           (lost :status 500 :message "Broken")
                                           (nil :status 404 :message "No such model")))
        (funcall (drover-opencode--switch-failure (current-buffer) "the model" (lambda (why) (setq told why)))
                 (apply #'opencode-error--make :method 'post :path "/api/session/ses_1/model" keys))
        (should (string-search (plist-get keys :message) told))
        (should (eq (get-text-property 0 'drover-failure told) failure))))))

(ert-deftest drover-opencode-test-command-checked ()
  "A prompt that begins with a command the service is known to offer is checked as a command."
  (drover-opencode-test-with-commands
    (let ((checked nil))
      (cl-letf (((symbol-function 'opencode-check-send)
                 (lambda (request) (push request checked) '((cache . "warm")))))
        (should (equal (drover-opencode--check session "/review HEAD" nil)
                       '(:metadata ((cache . "warm")) :waits nil)))
        (should (eq (plist-get (car checked) :kind) 'command))
        (should (equal (plist-get (car checked) :name) "review"))
        (should (equal (plist-get (car checked) :arguments) "HEAD"))
        (should (equal (plist-get (car checked) :text) "/review HEAD"))
        (dolist (text '("/nosuch thing" "/handoff" "Plain words"))
          (drover-opencode--check session text nil)
          (should (eq (plist-get (car checked) :kind) 'prompt))
          (should (equal (plist-get (car checked) :text) text)))
        ;; Commands not known yet: checked as a prompt, nothing waited for.
        (setq catalog (opencode-error--make :method 'get :message "down"))
        (drover-opencode--check session "/review HEAD" nil)
        (should (eq (plist-get (car checked) :kind) 'prompt))))))

;;;; Drafts, shown and edited where they were written

(defun drover-opencode-test-drafts-program (id &rest calls)
  "Write the block of a code mode program ID making CALLS, each (TOOL . INPUT); return it.
TOOL is create or update, of drover's drafts, or plan, which makes one
of Terraform."
  (opencode-tool-start id "execute")
  (opencode-tool-update
   id :input '((code . "await tools[\"anvil-tools\"][\"drover-draft-create\"]({})"))
   :status "completed" :output "done"
   :metadata `((toolCalls ((tool . "slack.read_thread") (status . "completed") (input (channel . "C1")))
                          ,@(mapcar (lambda (call)
                                      `((tool . ,(if (eq (car call) 'plan) "anvil-tools.drover-plan-create"
                                                   (format "anvil-tools.drover-draft-%s" (car call))))
                                        (status . "completed") (input . ,(cdr call))))
                                    calls)))))

(defun drover-opencode-test-draft-text ()
  "Return the text of the draft #1 the current buffer shows to edit, or nil."
  (when-let* ((overlay (opencode-editable-find (list 'drover-draft '(opencode . "ses_1") 1))))
    (opencode-editable-text overlay)))

(ert-deftest drover-opencode-test-drafts-edited-in-place ()
  "A draft shows under the last call that wrote it, its text edited in place, its keys acting on it."
  (skip-unless (fboundp 'opencode-editable))
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let* ((drover-drafts--table nil)
             (drover-drafts-changed-hook (list #'drover-opencode--drafts-changed))
             (drover-drafts-before-send-functions (list #'drover-opencode--drafts-before-send))
             (drover-opencode--drafts-buffers nil)
             (opencode-editable-commit-delay 3600)
             (sent nil)
             (drover-drafts-senders `((slack . ,(lambda (draft callback)
                                                  (push draft sent)
                                                  (funcall callback '(:link "https://x.slack.com/archives/C1/p1"))))))
             (here (drover-opencode-test-session "ses_1"))
             (inhibit-message t))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (let ((key (drover-drafts--key here)))
              (drover-drafts-create here 'slack '(:channel "C1") "First words")
              (drover-opencode-test-drafts-program "call_1" '(create (kind . "slack") (text . "First words")
                                                                     (channel . "C1")))
              (drover-opencode--drafts-redraw)
              ;; Shown open under the call, its text to edit.
              (should (opencode-block-shows-result-p (opencode-block "call_1")))
              (should (equal (drover-opencode-test-draft-text) "First words"))
              (should (string-search "**Draft #1** · Slack · C1" (buffer-string)))
              ;; Revised: the update shows it, the create as any call.
              (drover-drafts-revise key 1 nil "Second words")
              (drover-opencode-test-drafts-program "call_2" '(update (number . 1) (text . "Second words")))
              (drover-opencode--drafts-redraw)
              (should (equal (drover-opencode--draft-calls here) '(("call_1" 1 1) ("call_2" 1 1))))
              (should (equal (drover-opencode-test-draft-text) "Second words"))
              (should (eql (drover-opencode-test-count-drafts) 1))
              ;; Edited in place: the agent cannot change it meanwhile; kept as drover's.
              (let ((overlay (opencode-editable-find (list 'drover-draft key 1))))
                (goto-char (overlay-end overlay))
                (insert ", mine")
                (should (drover-drafts--editors key 1))
                (should-error (drover-drafts-revise key 1 nil "No"))
                ;; Its keys, on it.
                (should (eq (key-binding (kbd "C-c C-c")) #'drover-drafts-send-now))
                (should (equal (drover-drafts-at-point) (cons here 1)))
                (opencode-editable-commit overlay))
              (should (equal (plist-get (drover-drafts-get key 1) :text) "Second words, mine"))
              (should-not (drover-drafts--editors key 1))
              ;; The agent's change shows, once it read the user's.
              (drover-drafts-seen key '(1))
              (drover-drafts-revise key 1 nil "Third words")
              (drover-opencode--drafts-redraw)
              (should (equal (drover-opencode-test-draft-text) "Third words"))
              ;; Edits not kept yet go with it as it is sent.
              (goto-char (overlay-end (opencode-editable-find (list 'drover-draft key 1))))
              (insert "!")
              (call-interactively #'drover-drafts-send-now)
              (should (equal (plist-get (car sent) :text) "Third words!"))
              (drover-opencode--drafts-redraw)
              ;; Sent: shown as it went, no longer to edit.
              (should-not (drover-opencode-test-draft-text))
              (should (string-search "Sent:" (buffer-string)))
              (should (string-search "https://x.slack.com/archives/C1/p1" (buffer-string))))))))))

(ert-deftest drover-opencode-test-drafts-files-shown ()
  "The files a draft carries show under its call, each a line, C-c C-d on one removing it."
  (skip-unless (fboundp 'opencode-editable))
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let* ((drover-drafts--table nil)
             (drover-drafts-changed-hook (list #'drover-opencode--drafts-changed))
             (drover-opencode--drafts-buffers nil)
             (opencode-editable-commit-delay 3600)
             (here (drover-opencode-test-session "ses_1"))
             (one (expand-file-name "report_v1.txt" drover-state-directory))
             (two (expand-file-name "shot.png" drover-state-directory))
             (inhibit-message t))
        (with-temp-file one (insert "1234"))
        (with-temp-file two (insert "12"))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (let ((key (drover-drafts--key here)))
              (drover-drafts-create here 'slack '(:channel "C1") "See attached"
                                    (drover-drafts-check-files 'slack (list one two)))
              (drover-opencode-test-drafts-program "call_1" '(create (kind . "slack") (text . "See attached")
                                                                     (channel . "C1")))
              (drover-opencode--drafts-redraw)
              ;; Each named with its size, as written: no Markdown read in a name.
              (should (string-search "report_v1.txt (4 B) in " (buffer-string)))
              (should (string-search "shot.png (2 B) in " (buffer-string)))
              (should (string-search "removes a file" (buffer-string)))
              (goto-char (point-min))
              (search-forward "shot.png (2 B)")
              (should (equal (drover-drafts-file-at-point) two))
              (should (eq (key-binding (kbd "C-c C-d")) #'drover-drafts-remove-file-at-point))
              (call-interactively #'drover-drafts-remove-file-at-point)
              (should (equal (mapcar (lambda (file) (plist-get file :path)) (plist-get (drover-drafts-get key 1) :files))
                             (list one)))
              (drover-opencode--drafts-redraw)
              (should-not (string-search "shot.png (2 B)" (buffer-string)))
              (should (string-search "report_v1.txt (4 B)" (buffer-string))))))))))

(ert-deftest drover-opencode-test-drafts-status-keys ()
  "The keys a draft's status line names show unquoted, in the face of keys in help, wherever point is."
  (skip-unless (fboundp 'opencode-editable))
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let* ((drover-drafts--table nil)
             (drover-drafts-changed-hook (list #'drover-opencode--drafts-changed))
             (drover-opencode--drafts-buffers nil)
             (opencode-editable-commit-delay 3600)
             (here (drover-opencode-test-session "ses_1"))
             (file (expand-file-name "report.txt" drover-state-directory))
             (inhibit-message t))
        (with-temp-file file (insert "1234"))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (let ((key (drover-drafts--key here)))
              (drover-drafts-create here 'slack '(:channel "C1") "Words"
                                    (drover-drafts-check-files 'slack (list file)))
              (drover-opencode-test-drafts-program "call_1" '(create (kind . "slack") (text . "Words")
                                                                     (channel . "C1")))
              (cl-flet ((check (status keys)
                          ;; Drawn with point off the draft, where its keys do not act.
                          (goto-char (point-min))
                          (should-not (drover-opencode--draft-at (point)))
                          (drover-opencode--drafts-redraw)
                          (font-lock-ensure)
                          (goto-char (point-min))
                          (search-forward status)
                          (let ((start (line-beginning-position))
                                (end (line-end-position)))
                            ;; No quote left of Markdown's backticks, which Emacs's quoting turned curly.
                            (should-not (string-match-p "[`‘’]" (buffer-substring-no-properties start end)))
                            (dolist (binding keys)
                              (goto-char start)
                              (should (search-forward (concat binding " ") end t))
                              ;; As a buffer in Font Lock mode shows it: a face Markdown gave, else the key's own.
                              (should (cl-loop for at from (match-beginning 0) below (1- (match-end 0))
                                               always (memq 'help-key-binding
                                                            (ensure-list (or (get-text-property at 'face)
                                                                             (get-text-property at 'font-lock-face))))))))))
                (check "Waiting for you." '("C-c C-c" "C-c C-a" "C-c '" "C-c C-t" "C-c C-d" "C-c C-k"))
                (drover-drafts-approve key 1 t 'prompt)
                (check "Approved by your prompt" '("C-c C-c" "C-c C-a"))))))))))

(ert-deftest drover-opencode-test-plans-shown ()
  "A plan of Terraform shows whole under the call that made it, to read alone, its keys acting on it."
  (skip-unless (fboundp 'opencode-editable))
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let* ((drover-drafts--table nil)
             (drover-drafts-changed-hook (list #'drover-opencode--drafts-changed))
             (drover-opencode--drafts-buffers nil)
             (here (drover-opencode-test-session "ses_1"))
             (inhibit-message t)
             (plan (lambda (text)
                     (drover-drafts-create here 'terraform '(:directory "/srv/dns_a_b" :host "citadel" :program "terraform"
                                                                        :secrets (("TOKEN" . "aiur/token")))
                                           text nil '(:run "a1" :digest "d")
                                           (drover-drafts-terraform-origin "/srv/dns_a_b" "citadel"))))
             (input '(plan (directory . "/srv/dns_a_b") (host . "citadel"))))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (let ((key (drover-drafts--key here)))
              (funcall plan "Plan: 1 to add\n\n  + resource \"a_b_c\"\n  # *x* will be created")
              (funcall plan "Plan: 2 to add\n\n  + second")
              ;; The first plan's call is gone from the buffer: the last call made the last plan.
              (drover-opencode-test-drafts-program "call_2" input)
              (should (equal (drover-opencode--draft-calls here) '(("call_2" 1 2))))
              (drover-opencode--drafts-redraw)
              (should (string-search "**Plan #2** · Terraform · citadel:/srv/dns_a_b" (buffer-string)))
              (should (string-search "With TOKEN from pass aiur/token" (buffer-string)))
              (drover-opencode-test-drafts-program "call_3" '(plan (directory . "/srv/other")))
              (should (equal (drover-opencode--draft-calls here) '(("call_2" 1 2) ("call_3" 1 nil))))
              ;; To read alone, in the face of what each line changes.
              (should (zerop (drover-opencode-test-count-drafts)))
              (goto-char (point-min))
              (search-forward "+ second")
              (font-lock-ensure)
              (should (eq (get-text-property (1- (point)) 'font-lock-face) 'success))
              (should (equal (drover-drafts-at-point) (cons here 2)))
              (should (eq (key-binding (kbd "C-c C-a")) #'drover-drafts-approve-toggle))
              (drover-drafts-approve key 2 t)
              (drover-opencode--drafts-redraw)
              (should (string-search "the agent applies this very plan" (buffer-string)))
              (drover-drafts--put key 2 :status 'sending)
              (drover-drafts-settle key 2 '(:failure "Error: *no* good" :spent t) nil)
              (drover-opencode--drafts-redraw)
              (should (string-search "Error: *no* good" (buffer-string)))
              (should (string-search "applied no more" (buffer-string))))))))))

(defun drover-opencode-test-count-drafts ()
  "Return how many drafts the current buffer shows to edit."
  (length (seq-filter (lambda (overlay) (overlay-get overlay 'opencode-editable))
                      (overlays-in (point-min) (point-max)))))

;;;; The list of items, shown where it was given

(defconst drover-opencode-test-items-tool "anvil-tools_drover-session-items-set"
  "The name OpenCode gives the tool drover-session-items-set.")

(defun drover-opencode-test-items-call (id input)
  "Write the block of call ID of the items tool given INPUT, completed; return it."
  (opencode-tool-start id drover-opencode-test-items-tool)
  (opencode-tool-update id :input input :status "completed" :output "{\"outcome\":\"kept\"}"))

(defun drover-opencode-test-items-program (id &rest inputs)
  "Write the block of a code mode program ID calling the items tool with each of INPUTS."
  (opencode-tool-start id "execute")
  (opencode-tool-update
   id :input '((code . "await tools[\"anvil-tools\"][\"drover-session-items-set\"]({})"))
   :status "completed" :output "done"
   :metadata `((toolCalls ((tool . "slack.get_user") (status . "completed") (input (name_or_id . "U1")))
                          ,@(mapcar (lambda (input)
                                      `((tool . "anvil-tools.drover-session-items-set") (status . "completed")
                                        (input . ,input)))
                                    inputs)))))

(defun drover-opencode-test-shown-tables ()
  "Return the rows of the tables the current buffer shows, their numbers and titles."
  (let ((rows nil))
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^| *\\([0-9]+\\) *| *[^|\n]+| *\\([^|]*?\\) *|" nil t)
        (push (format "%s %s" (match-string-no-properties 1) (match-string-no-properties 2)) rows)))
    (nreverse rows)))

(defun drover-opencode-test-row (number)
  "Return the start of the row of item NUMBER in the table this buffer shows."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (format "^| *%d *|" number))
    (line-beginning-position)))

(defun drover-opencode-test-status (number)
  "Return the status cell of item NUMBER in the table this buffer shows."
  (save-excursion
    (goto-char (drover-opencode-test-row number))
    (string-trim (nth 2 (split-string (buffer-substring-no-properties (point) (line-end-position)) "|")))))

(ert-deftest drover-opencode-test-items-shown ()
  "The last call that gave a session's list as a whole shows it, as drover's table.
In the session's buffer, open, as what the call returned; drawn again
as the list changes.  A call updating some items of a longer list
shows nothing, and leaves the table where it is."
  (should (eq (alist-get drover-opencode-test-items-tool opencode-tool-result-functions nil nil #'equal)
              #'drover-opencode--items-result))
  (should (memq #'drover-opencode--items-replayed opencode-session-replayed-hook))
  (should (memq #'drover-opencode--items-block-finished opencode-blocks-finished-functions))
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1") (drover-opencode-test-entry "ses_2"))
    (drover-start)
    (drover-test-with-state
      (let ((drover-items--table nil)
            (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
            (drover-items-changed-hook (list #'drover-opencode--items-changed))
            (drover-opencode--items-buffers nil)
            (session (drover-opencode-test-session "ses_1")))
        (drover-opencode-test-with-buffers '("" "")
          (with-current-buffer (nth 0 buffers)
            (should (equal (drover-session-key (drover-buffer-session (current-buffer))) '(opencode . "ses_1")))
            ;; A call for a session without a list shows as any other.
            (let ((first (drover-opencode-test-items-call
                          "call_1" '((items ((title . "Cache key") (status . "open"))
                                            ((title . "Old fix") (status . "done")))))))
              (should-not (opencode-block-shows-result-p first))
              (should-not (overlay-get first 'opencode-expanded))
              ;; Its line tells how many items it gave, not the items, its arguments.
              (let ((line (buffer-substring-no-properties (overlay-start first) (1- (overlay-end first)))))
                (should (string-suffix-p "  2 items" line))
                (should-not (string-search "Cache key" line)))
              ;; The list given, as the call gave it: it shows it, open, drover's table.
              (drover-items-set session (list (list :title "Cache key" :status 'open :next "Measure it")
                                              (list :title "Old fix" :status 'done))
                                t)
              ;; Its buffer alone is drawn again, a moment later.
              (should (timerp drover-opencode--items-timer))
              (should (equal drover-opencode--items-buffers (list (nth 0 buffers))))
              (drover-opencode--items-redraw)
              (should (opencode-block-shows-result-p first))
              (should (overlay-get first 'opencode-expanded))
              (should (equal (drover-opencode-test-shown-tables) '("1 Cache key" "2 Old fix")))
              (should (string-search "Measure it" (buffer-string)))
              ;; Under it, the keys of its rows.
              (should (string-search "change where its item goes" (buffer-string)))
              ;; The list changes, a piece handed over there: drawn again, a moment later, under the same call.
              (drover-items-set session (list (list :title "Later" :status 'blocked)))
              (should (equal drover-opencode--items-buffers (list (nth 0 buffers))))
              (drover-opencode--items-redraw)
              (should (opencode-block-shows-result-p first))
              (should (equal (drover-opencode-test-shown-tables) '("1 Cache key" "2 Old fix" "3 Later")))
              ;; A later call that updates an item of the longer list, or gives another session's list,
              ;; leaves it there: the table is not written after each update.
              (drover-items-set session (list (list :id 1 :title "Cache key" :status 'blocked)) t)
              (drover-opencode-test-items-call "call_2" '((items ((id . 1) (title . "Cache key") (status . "blocked")))
                                                          (review)))
              (drover-opencode-test-items-call "call_3" '((items ((title . "Theirs") (status . "open")))
                                                          (key . "opencode/ses_2")))
              ;; A call of the tool completing has its buffer drawn again.
              (should (equal drover-opencode--items-buffers (list (nth 0 buffers))))
              (drover-opencode--items-redraw)
              (should (opencode-block-shows-result-p first))
              (should-not (opencode-block-shows-result-p (opencode-block "call_2")))
              (should-not (opencode-block-shows-result-p (opencode-block "call_3")))
              (should (equal (drover-opencode--items-calls session) '(("call_1"))))
              (should (equal (drover-opencode-test-status 1) "x blocked"))
              ;; A later one from a code mode program, naming the session itself and giving every item,
              ;; takes it: one table shows.  Its other call updates one item, and shows nothing.
              (drover-items-set session (list (list :id 1 :title "Cache key" :status 'open)
                                              (list :id 2 :title "Old fix" :status 'done)
                                              (list :id 3 :title "Later" :status 'blocked))
                                t)
              (let ((program (drover-opencode-test-items-program
                              "call_4" '((items ((id . 2) (title . "Old fix") (status . "done"))))
                              '((items ((id . 1) (title . "Cache key") (status . "open"))
                                       ((id . 2) (title . "Old fix") (status . "done"))
                                       ((id . 3) (title . "Later") (status . "blocked")))
                                (key . "opencode/ses_1")))))
                (drover-opencode--items-redraw)
                (should-not (opencode-block-shows-result-p first))
                (should-not (overlay-get first 'opencode-expanded))
                ;; Its second call of the tool, the third of the program.
                (should (equal (opencode-block-shows-result-p program) '(2)))
                (should (overlay-get program 'opencode-expanded))
                (should (equal (drover-opencode-test-shown-tables) '("1 Cache key" "2 Old fix" "3 Later")))
                (should (equal (drover-opencode--items-calls session)
                               '(("call_1") ("call_4" . 2))))
                ;; The line of each of its calls tells what it gave.
                (should (equal (mapcar (lambda (child)
                                         (car (last (split-string
                                                     (buffer-substring-no-properties (overlay-start child)
                                                                                     (1- (overlay-end child)))
                                                     "  " t))))
                                       (seq-subseq (overlay-get program 'opencode-children) 1 3))
                               '("1 item" "3 items")))
                ;; A piece handed over since adds an item: the table stays under that call.
                (drover-items-set session (list (list :title "Handed over" :status 'open)))
                (drover-opencode--items-redraw)
                (should (equal (opencode-block-shows-result-p program) '(2)))
                (should (equal (drover-opencode-test-shown-tables)
                               '("1 Cache key" "2 Old fix" "3 Later" "4 Handed over"))))))
          ;; The other session's buffer shows nothing of it, and its own list once it has one.
          (with-current-buffer (nth 1 buffers)
            (drover-opencode-test-items-call "call_5" '((items ((title . "Of the other") (status . "open")))))
            (drover-opencode--items-redraw)
            (should-not (drover-opencode-test-shown-tables))
            (drover-items-set (drover-opencode-test-session "ses_2") (list (list :title "Of the other" :status 'open))
                              t)
            (should (equal drover-opencode--items-buffers (list (nth 1 buffers))))
            (drover-opencode--items-redraw)
            (should (equal (drover-opencode-test-shown-tables) '("1 Of the other"))))
          ;; A transcript written again has its buffer drawn again too.
          (with-current-buffer (nth 0 buffers)
            (run-hooks 'opencode-session-replayed-hook)
            (should (equal drover-opencode--items-buffers (list (nth 0 buffers))))
            (drover-opencode--items-redraw)
            (should (equal (drover-opencode-test-shown-tables)
                           '("1 Cache key" "2 Old fix" "3 Later" "4 Handed over")))))))))

(ert-deftest drover-opencode-test-items-whole ()
  "A call gave a list as a whole when it added an item, or gave every item the list held."
  (let ((session (drover-session-create :backend 'opencode :id "ses_1" :title "One" :status 'idle))
        (list '(:whole 3 :items ((:id 1) (:id 2) (:id 3) (:id 4)))))
    (cl-flet ((shows (input &optional of) (drover-opencode--items-shows-p input session (or of list))))
      ;; Adding an item, with updates or not; as a string of JSON, as some clients send arrays.
      (should (shows '((items ((title . "New") (status . "open"))))))
      (should (shows '((items ((id . 2) (title . "Two")) ((title . "New"))))))
      (should (shows '((items . "[{\"title\":\"New\",\"status\":\"open\"}]"))))
      ;; Every item it held then: item 4 was added since, by a piece handed over.
      (should (shows '((items ((id . 1)) ((id . 2)) ((id . 3))))))
      (should (shows '((items . [((id . 3)) ((id . "2")) ((id . 1))]))))
      ;; Some items of a longer list, the last ones too; no item at all.
      (should-not (shows '((items ((id . 1))))))
      (should-not (shows '((items ((id . 2)) ((id . 3))))))
      (should-not (shows '((items ((id . 4))))))
      (should-not (shows '((items))))
      ;; A list an older drover kept tells nothing of it: every item it holds now.
      (should (shows '((items ((id . 1)) ((id . 2)))) '(:items ((:id 1) (:id 2)))))
      (should-not (shows '((items ((id . 1)))) '(:items ((:id 1) (:id 2)))))
      ;; Its own list: a key naming itself, not another session; a review, which older text passes, counts for nothing.
      (should (shows '((items ((title . "New"))) (key . "opencode/ses_1") (review))))
      (should (shows '((items ((title . "New"))) (review . t))))
      (should-not (shows '((items ((title . "New"))) (key . "opencode/ses_2"))))
      ;; In a turn of a command listing the items, any call giving its own list.
      (should (drover-opencode--items-shows-p '((items ((id . 1)))) session list t))
      (should-not (drover-opencode--items-shows-p '((items ((id . 1))) (key . "opencode/ses_2")) session list t)))))

(defun drover-opencode-test-prompt (text)
  "Write TEXT where the transcript ends, as opencode.el writes a prompt sent."
  (let ((inhibit-read-only t)
        (mark (process-mark (get-buffer-process (current-buffer)))))
    (save-excursion
      (goto-char mark)
      (insert (propertize text 'opencode-prompt t) "\n")
      (set-marker mark (point)))))

(ert-deftest drover-opencode-test-items-in-a-listing-turn ()
  "In a turn of /threads, the last call giving the list shows it, whatever items it gave.
An agent sent /threads gave the 16 items of a list of 22 that changed;
the call gave no list as a whole, and the buffer showed no list.  The
turns of other prompts keep the rule of a list given whole."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let ((drover-items--table nil)
            (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
            (drover-items-changed-hook (list #'drover-opencode--items-changed))
            (drover-opencode--items-buffers nil)
            (session (drover-opencode-test-session "ses_1"))
            (inhibit-message t))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (drover-items-set session (list (list :title "One" :status 'open) (list :title "Two" :status 'open)
                                            (list :title "Three" :status 'open))
                              t)
            (cl-flet ((calls () (mapcar #'car (drover-opencode--items-calls session))))
              ;; /turns updates an item: nothing shows.
              (drover-opencode-test-prompt "/turns")
              (drover-opencode-test-items-call "call_1" '((items ((id . 1) (title . "One") (status . "done")))))
              (should-not (calls))
              ;; /threads gives the items that changed, from a program: that call shows the list.
              (drover-opencode-test-prompt "/threads")
              (drover-opencode-test-items-program "call_2" '((items ((id . 1) (title . "One") (status . "done"))
                                                                    ((id . 2) (title . "Two") (status . "done")))))
              (should (equal (drover-opencode--items-calls session) '(("call_2" . 1))))
              (drover-opencode--items-redraw)
              (should (equal (drover-opencode-test-shown-tables) '("1 One" "2 Two" "3 Three")))
              ;; Another /turns leaves it there.
              (drover-opencode-test-prompt "/turns")
              (drover-opencode-test-items-call "call_3" '((items ((id . 3) (title . "Three") (status . "done")))))
              (should (equal (calls) '("call_2")))
              ;; /threads with an argument, its call made directly, shows it under that call.
              (drover-opencode-test-prompt "/threads 3")
              (drover-opencode-test-items-call "call_4" '((items ((id . 3) (title . "Three") (status . "open")))))
              (should (equal (calls) '("call_2" "call_4")))
              ;; A prompt merely naming the command does not.
              (drover-opencode-test-prompt "Run /threads later")
              (drover-opencode-test-items-call "call_5" '((items ((id . 2) (title . "Two") (status . "open")))))
              (should (equal (calls) '("call_2" "call_4"))))))))))

(ert-deftest drover-opencode-test-items-keys ()
  "On a row of the table, left and right change where its item goes, and C-c C-c applies; elsewhere they are the buffer's."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let ((drover-items--table nil)
            (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
            (drover-items-destination-icons '((keep . "=") (subagent . "@") (session . "+") (fork . "Y") (save . "~")))
            (drover-items-changed-hook (list #'drover-opencode--items-changed))
            (drover-opencode--items-buffers nil)
            (session (drover-opencode-test-session "ses_1"))
            (inhibit-message t))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (should drover-opencode-items-mode)
            (should (eq drover-prompt-quote-function #'drover-opencode--items-quote))
            (drover-opencode-test-items-call
             "call_1" '((items ((title . "Cache key") (status . "open")) ((title . "Old fix") (status . "done"))
                               ((title . "Vendor") (status . "blocked")))))
            (drover-items-set session (list (list :title "Cache key" :status 'open :next "Measure it"
                                                  :link '("https://example.com/cache" . "the bug")
                                                  :note "Seen on Core\nand on Reaver")
                                            (list :title "Old fix" :status 'done)
                                            (list :title "Vendor" :status 'blocked))
                              t)
            (drover-opencode--items-redraw)
            (should (equal (drover-opencode-test-shown-tables)
                           '("1 [[https://example.com/cache][Cache key]]" "2 Old fix" "3 Vendor")))
            (let ((usual (progn (goto-char (point-min)) (key-binding (kbd "<right>"))))
                  (usual-apply (progn (goto-char (point-min)) (key-binding (kbd "C-c C-c")))))
              (should-not (eq usual #'drover-opencode-items-goes-next))
              ;; Off the rows, the keys are the buffer's: on the call's line, on the table's header, under the table.
              (dolist (position (list (point-min)
                                      (overlay-start (opencode-block "call_1"))
                                      (save-excursion (goto-char (point-min)) (search-forward "Status") (point))
                                      (save-excursion (goto-char (point-min)) (search-forward "change where") (point))
                                      (point-max)))
                (goto-char position)
                (should (eq (key-binding (kbd "<right>")) usual))
                (should (eq (key-binding (kbd "C-c C-c")) usual-apply))
                (should-not (drover-opencode--items-row-at (point))))
              ;; On a row, anywhere in it, they are the table's.
              (goto-char (+ (drover-opencode-test-row 3) 4))
              (should (eql (drover-opencode--items-row-at (point)) 3))
              (should (eq (key-binding (kbd "<right>")) #'drover-opencode-items-goes-next))
              (should (eq (key-binding (kbd "<left>")) #'drover-opencode-items-goes-previous))
              (should (eq (key-binding (kbd "C-c C-c")) #'drover-opencode-items-apply))
              ;; RET there quotes the item, as C-' " does, not the row's text.
              (let ((quoted nil)
                    (opencode-old-input-function #'drover-opencode-quote-old-input))
                (cl-letf (((symbol-function 'drover-prompt--add) (lambda (text &rest _) (push text quoted))))
                  (call-interactively (key-binding (kbd "RET")))
                  (drover-prompt-add-context)
                  (let ((list (drover-items-list-of session)))
                    (should (equal (car quoted) (cadr quoted)))
                    (should (equal (car quoted)
                                   (drover-items-quote session list (list (nth 2 (plist-get list :items)))))))
                  ;; Off the table, the line as the transcript shows it.
                  (save-excursion
                    (goto-char (overlay-start (opencode-block "call_1")))
                    (drover-opencode-quote-old-input "Shown line" (current-buffer)))
                  (should (string-search "Shown line" (car quoted))))))
            ;; An item that stays shows its status alone; turned, the icon of where it goes after it.
            (should (equal (drover-opencode-test-status 3) "x blocked"))
            (call-interactively #'drover-opencode-items-goes-next)
            (should (eq (drover-items-goes (drover-items--find (drover-items-list-of session) 3)) 'subagent))
            ;; Drawn at once, point still on its row: the next key turns the same item.
            (should (equal (drover-opencode-test-status 3) "x blocked @"))
            (should (eql (drover-opencode--items-row-at (point)) 3))
            (should (= (point) (+ (drover-opencode-test-row 3) 4)))
            (call-interactively #'drover-opencode-items-goes-next)
            (should (equal (drover-opencode-test-status 3) "x blocked +"))
            (call-interactively #'drover-opencode-items-goes-previous)
            (call-interactively #'drover-opencode-items-goes-previous)
            (should (equal (drover-opencode-test-status 3) "x blocked"))
            (call-interactively #'drover-opencode-items-goes-previous)
            (should (equal (drover-opencode-test-status 3) "x blocked ~"))
            (should (eql (drover-opencode--items-row-at (point)) 3))
            ;; One table, and the side list's own choice: the list holds it.
            (should (length= (drover-opencode-test-shown-tables) 3))
            (should (eq (plist-get (drover-items--find (drover-items-list-of session) 3) :goes) 'save))
            ;; A choice made elsewhere, as in the side list, shows here, a point in the table kept on its row.
            (goto-char (drover-opencode-test-row 1))
            (drover-items-set-goes (drover-items--key session) 1 'fork)
            (drover-opencode--items-redraw)
            (should (equal (drover-opencode-test-status 1) "o open Y"))
            (should (= (point) (drover-opencode-test-row 1)))
            ;; An item done goes nowhere.
            (goto-char (drover-opencode-test-row 2))
            (call-interactively #'drover-opencode-items-goes-next)
            (should (equal (drover-opencode-test-status 2) "v done"))
            ;; C-c C-c applies the choices of the session's list.
            (let ((applied nil))
              (cl-letf (((symbol-function 'drover-items-apply-session)
                         (lambda (session) (push (drover-session-key session) applied))))
                (call-interactively #'drover-opencode-items-apply))
              (should (equal applied '((opencode . "ses_1")))))
            ;; Rows quoted are quoted as their items, whole, whatever part of them the region holds.
            (let* ((list (drover-items-list-of session))
                   (items (plist-get list :items))
                   (quote (drover-opencode--items-quote (+ (drover-opencode-test-row 1) 9)
                                                        (+ (drover-opencode-test-row 2) 3))))
              (should (equal quote (drover-items-quote session list (seq-take items 2))))
              (should (string-prefix-p "From agent session " quote))
              (should (string-search "- Item 1, open: Cache key\n  Link: [[https://example.com/cache][the bug]]\n  Goes: fork\n  Next: Measure it\n  Note: Seen on Core and on Reaver\n- Item 2, done: Old fix\n"
                                     quote))
              ;; One row, by its line; none off the table, where the buffer's text is quoted.
              (should (equal (drover-opencode--items-quote (drover-opencode-test-row 3)
                                                           (save-excursion (goto-char (drover-opencode-test-row 3))
                                                                           (line-end-position)))
                             (drover-items-quote session list (last items))))
              (should-not (drover-opencode--items-quote (point-min) (drover-opencode-test-row 2)))
              (should-not (drover-opencode--items-quote (point-min) (+ (point-min) 3))))))))))

(ert-deftest drover-opencode-test-items-of-another-host ()
  "A session of another host, in a buffer of that host's service, shows the list its host told."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (let* ((key '(remote:core opencode . "ses_9"))
           (there (drover-session-create :backend 'remote:core :id '(opencode . "ses_9") :host "core"
                                         :title "There" :status 'idle))
           (drover-remote-items--lists (make-hash-table :test #'equal))
           (drover-items-status-icons '((open . "o") (done . "v")))
           (wanted nil))
      (cl-letf (((symbol-function 'drover-remote-items-want) (lambda (key) (push key wanted))))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            ;; As the remote layer tells the session of a buffer of that host's service.
            (setq-local drover-session-at-point-function (lambda () there))
            ;; Not read yet: asked of its host, the call as any other meanwhile.
            (let ((block (drover-opencode-test-items-call "call_1" '((items ((title . "From there") (status . "open")))
                                                                     (key . "opencode/ses_9")))))
              (should (equal wanted (list key)))
              (should-not (opencode-block-shows-result-p block))
              ;; Told: the table of what that host holds.
              (puthash key
                       (list :read 1.0
                             :list (list :key key :host "core"
                                         :items (list (list :id 1 :title "From there" :status 'open
                                                            :there (list :found nil :sessions nil)))))
                       drover-remote-items--lists)
              ;; As the list read arrives: told by its key, the session's own.
              (drover-opencode--items-changed key)
              (should (equal drover-opencode--items-buffers (list (nth 0 buffers))))
              (drover-opencode--items-redraw)
              (should (opencode-block-shows-result-p block))
              (should (equal (drover-opencode-test-shown-tables) '("1 From there"))))))))))

(defun drover-opencode-test-threads-program (id)
  "Write the block of the program ID that gave the list in a /threads turn; return it.
As the service kept that of ses_dec5d6f72ffeRo3yL2gf2oDZdj: two calls,
drover-session-items, without input, then drover-session-items-set,
given every item with its number."
  (opencode-tool-start id "execute")
  (opencode-tool-update
   id :input '((code . "const T = tools[\"anvil-tools\"];\nconst r = await T[\"drover-session-items\"]({});"))
   :status "completed" :output "{\"count\":3,\"show\":true}"
   :metadata '((toolCalls ((tool . "anvil-tools.drover-session-items") (status . "completed"))
                          ((tool . "anvil-tools.drover-session-items-set") (status . "completed")
                           (input (items ((id . 1) (title . "Review 30 days of sessions") (status . "done"))
                                         ((id . 2) (title . "Check the web") (status . "done"))
                                         ((id . 3) (title . "Hand-off commands") (status . "open"))))))
               (truncated . :false))))

(defun drover-opencode-test-indentation (block)
  "Return the columns the expansion of BLOCK is indented by, its margin's bar aside."
  (let ((content (overlay-get block 'opencode-content-overlay)))
    (should (overlay-buffer content))
    (string-width (substring-no-properties (overlay-get content 'line-prefix) 1))))

(ert-deftest drover-opencode-test-items-in-a-threads-turn ()
  "The list given at the end of a /threads turn shows open and unindented, in the session's buffer and in a relay's.
The call one of two of a code mode program, as agents make it, or made
directly; the turn has no reply after it."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let* ((drover-items--table nil)
             (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
             (drover-items-destination-icons '((keep . "=") (subagent . "@") (session . "+") (fork . "Y") (save . "~")))
             (drover-items-changed-hook (list #'drover-opencode--items-changed))
             (drover-opencode--items-buffers nil)
             (drover-remote-items--lists (make-hash-table :test #'equal))
             (here (drover-opencode-test-session "ses_1"))
             (key '(remote:reaver opencode . "ses_9"))
             (there (drover-session-create :backend 'remote:reaver :id '(opencode . "ses_9") :host "reaver"
                                           :title "There" :status 'idle))
             (titles '("1 Review 30 days of sessions" "2 Check the web" "3 Hand-off commands"))
             (inhibit-message t))
        (dolist (relay '(nil t))
          (dolist (direct '(nil t))
            (drover-opencode-test-with-buffers '("")
              (with-current-buffer (nth 0 buffers)
                (when relay
                  ;; As the remote layer tells the session of a buffer of that host's service.
                  (setq-local drover-session-at-point-function (lambda () there)))
                ;; The list, as its host holds it once the call gave it whole.
                (if relay
                    (puthash key
                             (list :read 1.0
                                   :list (list :key key :host "reaver" :whole 3
                                               :items (mapcar (lambda (item)
                                                                (append item (list :there (list :found nil :sessions nil))))
                                                              (list (list :id 1 :title "Review 30 days of sessions" :status 'done)
                                                                    (list :id 2 :title "Check the web" :status 'done)
                                                                    (list :id 3 :title "Hand-off commands" :status 'open)))))
                             drover-remote-items--lists)
                  ;; Afresh: the list of the turn before is not this one's.
                  (when (file-exists-p (drover-items-file))
                    (delete-file (drover-items-file)))
                  (setq drover-items--table nil)
                  (drover-items-set here (list (list :title "Review 30 days of sessions" :status 'done)
                                               (list :title "Check the web" :status 'done)
                                               (list :title "Hand-off commands" :status 'open))
                                    t))
                (let* ((block (if direct
                                  (drover-opencode-test-items-call
                                   "call_1" '((items ((id . 1) (title . "Review 30 days of sessions") (status . "done"))
                                                     ((id . 2) (title . "Check the web") (status . "done"))
                                                     ((id . 3) (title . "Hand-off commands") (status . "open")))))
                                (drover-opencode-test-threads-program "call_1")))
                       (session (drover-buffer-session (current-buffer))))
                  (should (equal (drover-session-key session) (if relay key '(opencode . "ses_1"))))
                  ;; A call of the tool completing has its buffer drawn again: nothing more is written after it.
                  (should (memq (nth 0 buffers) drover-opencode--items-buffers))
                  (drover-opencode--items-redraw)
                  (setq block (opencode-block "call_1"))
                  ;; Open, the table under the call that gave the list.
                  (should (overlay-get block 'opencode-expanded))
                  (should (equal (opencode-block-shows-result-p block) (if direct t '(1))))
                  (should (equal (drover-opencode--items-calls session) (list (cons "call_1" (if direct nil 1)))))
                  (should (equal (drover-opencode-test-shown-tables) titles))
                  (let ((call (if direct block (nth 1 (overlay-get block 'opencode-children)))))
                    (should (overlay-get call 'opencode-expanded))
                    ;; Not indented under a program's call: a table as wide as the window fits it.
                    (should (eql (drover-opencode-test-indentation call) 0))
                    (unless direct
                      (should-not (overlay-get (car (overlay-get block 'opencode-children)) 'opencode-expanded))
                      (should (string-suffix-p "  3 items"
                                               (buffer-substring-no-properties (overlay-start call)
                                                                               (1- (overlay-end call)))))))
                  ;; Its rows take the table's keys, in a relay as in the session's own buffer.
                  (goto-char (drover-opencode-test-row 3))
                  (should (eq (key-binding (kbd "<right>")) #'drover-opencode-items-goes-next))
                  (if relay
                      (let ((asked nil))
                        (cl-letf (((symbol-function 'drover-remote-items-set-goes)
                                   (lambda (session number goes)
                                     (push (list (drover-session-key session) number goes) asked))))
                          (call-interactively #'drover-opencode-items-goes-next))
                        (should (equal asked (list (list key 3 'subagent)))))
                    (call-interactively #'drover-opencode-items-goes-next)
                    (should (equal (drover-opencode-test-status 3) "o open @"))
                    (should (eql (drover-opencode--items-row-at (point)) 3))
                    (should (eql (drover-opencode-test-indentation
                                  (if direct
                                      (opencode-block "call_1")
                                    (nth 1 (overlay-get (opencode-block "call_1") 'opencode-children))))
                                 0))))))))))))

(ert-deftest drover-opencode-test-items-status-faces ()
  "In the table of a session's buffer, the icon of each status is in the face of its status."
  (drover-opencode-test-with (list (drover-opencode-test-entry "ses_1"))
    (drover-start)
    (drover-test-with-state
      (let ((drover-items--table nil)
            (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
            (drover-items-destination-icons '((keep . "=") (subagent . "@") (session . "+") (fork . "Y") (save . "~")))
            (drover-items-changed-hook (list #'drover-opencode--items-changed))
            (drover-opencode--items-buffers nil)
            (session (drover-opencode-test-session "ses_1"))
            (inhibit-message t))
        (drover-opencode-test-with-buffers '("")
          (with-current-buffer (nth 0 buffers)
            (drover-opencode-test-items-call
             "call_1" '((items ((title . "One") (status . "open")) ((title . "Two") (status . "blocked"))
                               ((title . "Three") (status . "scheduled")) ((title . "Four") (status . "done"))
                               ((title . "Five") (status . "decided")))))
            (drover-items-set session
                              (mapcar (lambda (status) (list :title (format "Item %s" status) :status status))
                                      drover-items-statuses)
                              t)
            (drover-opencode--items-redraw)
            (cl-flet ((icon (number)
                        (save-excursion
                          (goto-char (drover-opencode-test-row number))
                          (search-forward "|" nil nil 2)
                          (skip-chars-forward " ")
                          (point))))
              (dotimes (pass 2)
                (font-lock-ensure)
                (seq-do-indexed
                 (lambda (status index)
                   (let ((at (icon (1+ index)))
                         (face (drover-items--status-face status)))
                     (should (equal (buffer-substring-no-properties at (1+ at))
                                    (alist-get status drover-items-status-icons)))
                     ;; Over the face Markdown gives a cell, and on the icon alone.
                     (should (eq (car (ensure-list (get-text-property at 'face))) face))
                     (should-not (memq face (ensure-list (get-text-property (+ at 2) 'face))))))
                 drover-items-statuses)
                ;; So once where an item goes changed, the table drawn again.
                (when (zerop pass)
                  (goto-char (drover-opencode-test-row 1))
                  (call-interactively #'drover-opencode-items-goes-next)
                  (should (equal (drover-opencode-test-status 1) "o open @")))))
            ;; Nothing the buffer holds shows otherwise than a space between an icon and its word.
            (should-not (string-match-p (format "[%c%c%c]" #x2007 #xa0 #x202f) (buffer-string)))))))))

(ert-deftest drover-opencode-test-items-summary ()
  "A call of the items tool is described by how many items it gave."
  (should (equal (drover-opencode--items-summary '((items ((id . 1) (title . "A"))))) "1 item"))
  (should (equal (drover-opencode--items-summary '((items ((id . 1)) ((id . 2))) (review . t))) "2 items"))
  ;; Arrays as vectors, as a string of JSON, and none.
  (should (equal (drover-opencode--items-summary '((items . [((id . 1)) ((id . 2)) ((id . 3))]) (review))) "3 items"))
  (should (equal (drover-opencode--items-summary '((items . "[{\"title\":\"A\"},{\"title\":\"B\"}]"))) "2 items"))
  (should (equal (drover-opencode--items-summary '((items))) "0 items"))
  ;; As opencode.el describes the call, for each name the tool has.
  (dolist (tool drover-opencode-items-tools)
    (should (equal (opencode-tool-description tool '((items ((id . 1))) (review))) "1 item"))))

(ert-deftest drover-opencode-test-items-uninstalled ()
  "Unloading stops showing lists; an opencode.el that shows no result is left alone."
  (let ((opencode-tool-result-functions (copy-sequence opencode-tool-result-functions))
        (opencode-tool-summary-functions (copy-sequence opencode-tool-summary-functions))
        (opencode-session-replayed-hook (copy-sequence opencode-session-replayed-hook))
        (opencode-blocks-finished-functions (copy-sequence opencode-blocks-finished-functions))
        (drover-items-changed-hook (list #'drover-opencode--items-changed)))
    (drover-opencode--items-uninstall)
    (should-not (rassq #'drover-opencode--items-result opencode-tool-result-functions))
    (should-not (rassq #'drover-opencode--items-summary opencode-tool-summary-functions))
    (should-not (memq #'drover-opencode--items-changed drover-items-changed-hook))
    (should-not (memq #'drover-opencode--items-block-finished opencode-blocks-finished-functions))
    (let ((drover-opencode-items-tools '("lists_set" "other_set")))
      (drover-opencode--items-install)
      (should (equal (mapcar #'car (seq-filter (lambda (entry) (eq (cdr entry) #'drover-opencode--items-result))
                                               opencode-tool-result-functions))
                     '("other_set" "lists_set")))
      (should (eq (alist-get "lists_set" opencode-tool-summary-functions nil nil #'equal)
                  #'drover-opencode--items-summary))
      ;; A description the user gave one of them stays.
      (drover-opencode--items-uninstall)
      (setf (alist-get "other_set" opencode-tool-summary-functions nil nil #'equal) #'ignore)
      (drover-opencode--items-install)
      (should (eq (alist-get "other_set" opencode-tool-summary-functions nil nil #'equal) #'ignore))
      (should (eq (alist-get "lists_set" opencode-tool-summary-functions nil nil #'equal)
                  #'drover-opencode--items-summary)))))

;;;; The tests' own services

(ert-deftest drover-opencode-test-no-stray-service ()
  "A request to a service no test started is refused, and noted to fail the run.
So is reading a registration outside the temporary directory, which
would name the user's service; a test's registration is read, and its
service and peers' relays are reached."
  (require 'opencode-transport)
  (require 'opencode-service)
  (let ((drover-test-strays nil)
        (drover-test-services nil))
    (should-error (opencode-transport-request 'get "http://127.0.0.1:9/api/info"))
    (should (string-prefix-p "sent GET http://127.0.0.1:9/api/info, in drover-opencode-test-no-stray-service:\n"
                             (car drover-test-strays)))
    (let ((opencode-service-registration-file (expand-file-name "~/.drover-test-nowhere/service.json")))
      (should-not (opencode-service-read-registration)))
    (should (string-prefix-p "read the service registration " (car drover-test-strays)))
    (should (string-prefix-p "Tests reached services no test started, 2 times:" (drover-test--strays-check)))
    (setq drover-test-strays nil)
    (let* ((directory (make-temp-file "drover-test-service" t))
           (opencode-service-registration-file (expand-file-name "service.json" directory)))
      (unwind-protect
          (progn
            (with-temp-file opencode-service-registration-file
              (insert "{\"url\": \"http://127.0.0.1:9\", \"password\": \"secret\"}"))
            (should (equal (plist-get (opencode-service-read-registration) :url) "http://127.0.0.1:9")))
        (delete-directory directory t)))
    (should (drover-test--service-p "http://127.0.0.1:9/api/session"))
    (should-not (drover-test--service-p "http://127.0.0.1:90/api/session"))
    (should (drover-test--service-p "relay://core/api/session"))
    (should-not drover-test-strays)
    (should-not (drover-test--strays-check))))

(provide 'drover-opencode-test)
;;; drover-opencode-test.el ends here
