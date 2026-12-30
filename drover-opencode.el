;;; drover-opencode.el --- OpenCode sessions in drover  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools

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

;; The `opencode' backend: the sessions opencode.el tracks in its
;; `opencode-state' registry, which follows the service's event stream
;; whether or not a session has a buffer.  The registry is authoritative,
;; so every call of the :sessions function maps its entries afresh; only
;; the service's projects, which give sessions their display name, are
;; kept here, fetched when the backend starts and again whenever the
;; service reports a project change or the event stream reconnects.
;;
;; What a session runs, its agent, model, effort, provider and context,
;; the records tell as opencode.el's mode line does, through its displays,
;; which read the cached catalogs of the session's directory: drover
;; redraws as catalogs arrive.  The registry knows the context size of
;; the sessions it saw take a step; the others it fetches when asked,
;; and the backend asks for those a view shows (:prefetch).
;;
;; The backend also fits opencode.el's session buffers into drover's
;; keys: each tells its session (`drover-session-at-point-function') and
;; its prompt actions (`drover-prompt-define').  opencode.el lists no
;; sessions of its own: drover's list does, and drover's search
;; (`drover-search') searches what was said in its sessions through
;; `opencode-search-sessions', or `opencode-search' with an older
;; service, once opencode.el offers them.  RET anywhere in the
;; transcript of a session buffer quotes its line or the region in
;; drover's prompt, as `drover-prompt-dwim' does, without what the
;; transcript hides (`drover-opencode-quote-old-input', for
;; `opencode-old-input-function').  Withdrawing a pending prompt, from
;; its buffer or from the menu, puts it in drover's prompt, set to go to
;; that session (`drover-opencode-edit-withdrawn', for
;; `opencode-withdrawn-prompt-function'): its attachments come along,
;; each on its label, and go with the prompt to OpenCode sessions.
;; Interrupting, marking seen and deleting are confirmed, as archiving
;; is, so that acting on thousands of sessions keeps a few requests in
;; flight (:interrupt-confirms, :mark-seen-confirms, :delete-confirms).
;;
;; Older sessions, beyond those of the registry, come from the service
;; on demand (:history): every unarchived session, of every project;
;; so do the archived ones (:archived), which :unarchive restores.  The
;; service archives a session alone, its subagents staying unarchived:
;; they go with it, left out of the sessions in use and listed with the
;; archived ones (`drover-opencode--archived-above').  Both
;; are fetched again as sessions are archived, restored or deleted, and
;; as the event stream reconnects, while lists show them.  Archiving a
;; session closes its buffer (:close) once the service confirmed the
;; archive (:archive-confirms), as the session runs in the service,
;; input typed and not sent going to the kill ring; a refused archive
;; leaves the buffer open.
;; The recap of a session's last turn (:recap), which the list shows as
;; a session expands, is opencode.el's `opencode-session-last-turn'.
;;
;; The file also registers the `opencode' engine (see `drover-model'):
;; what a new OpenCode session would run, from the service's catalogs of
;; its directory, which opencode.el caches; the catalog's models, as a
;; model source; when OpenCode last took a prompt, from its database.
;; What a model runs without a variant is opencode.el's to know
;; (`opencode-model-default-variant').  The prompt (`drover-prompt')
;; starts sessions and sends to them through the backend's prompt
;; operations, which go through opencode.el's own: its session creation,
;; its send checks, its agent and model switches.
;;
;; `drover' loads this file once opencode.el is loaded.

;;; Code:

(require 'cl-lib)
(require 'drover-brief)
(require 'drover-core)
(require 'drover-keys)
(require 'drover-model)
(require 'drover-query)
(require 'drover-selection)
(require 'opencode)
(require 'seq)
(require 'subr-x)
(require 'url-util)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 51))
  (load "drover-core" nil t))

(declare-function drover-drafts-catch-up-waiting "drover-drafts" (backend))
(declare-function drover-prompts-match "drover-prompts" (wanted text))

;; Recent additions to opencode.el.
(declare-function opencode-fetch-sessions "opencode-sessions" (query callback &optional else cursor accumulated))
(declare-function opencode-session-delete "opencode-session" (id &optional then else))
(declare-function opencode-pending-prompts "opencode-inbox" (id))
(declare-function opencode-edit-pending-prompt "opencode-inbox" (&optional id session))
(declare-function opencode-inbox-entry "opencode-inbox" (id))
(declare-function opencode-inbox--shown "opencode-inbox" ())
(declare-function opencode-session-fork "opencode-session" (id &optional message-id))
(declare-function opencode-session-compact "opencode-session" (id))
(declare-function opencode-session-last-turn "opencode-session" (id callback))
(declare-function opencode-session-diff "opencode-session" (id callback &optional whole context))
(declare-function opencode-agent-display "opencode-display" (id &optional directory))
(declare-function opencode-catalog-pending-p "opencode-session" (kind &optional directory))
(declare-function opencode--sync-requests "opencode-requests" (callback))
(declare-function opencode-awaited-requests "opencode-requests" ())
(declare-function opencode-dismiss-awaited "opencode-requests" (requests &optional message))
(declare-function opencode--form-find "opencode-form" (key value))
(declare-function opencode--form-resolved "opencode-form" (id))
(declare-function opencode--field-options "opencode-form" (field))
(declare-function opencode-form-send "opencode-form" (entry &optional cancel))
(declare-function opencode-open-forms "opencode-form" ())
(declare-function opencode-form-fields "opencode-form" (form))
(declare-function opencode-form-question-p "opencode-form" (form))
(declare-function opencode-permission-reply "opencode-permission" (permission decision &optional message))
(defvar opencode-pending-permissions)

;; From opencode.el's versions that call the service's automations.
(declare-function opencode-automations "opencode-automations" (then &optional else session directory))
(declare-function opencode-automation-pause "opencode-automations" (id then &optional else))
(declare-function opencode-automation-resume "opencode-automations" (id then &optional else))
(declare-function opencode-automation-run "opencode-automations" (id then &optional else))
(declare-function opencode-automation-delete "opencode-automations" (id then &optional else))
(declare-function opencode-automation-replace "opencode-automations" (id edit then &optional else))

;; Several services, from opencode.el's version talking to several.
(declare-function opencode-call-with-service "opencode-common" (service function &rest arguments))
(declare-function opencode-service-remote-p "opencode-common" (&optional service))
(defvar opencode--buffer-service)
(defvar opencode-tool-result-functions)
(defvar opencode-tool-summary-functions)
(declare-function opencode-refresh-block "opencode-blocks" (overlay))
(declare-function opencode-catalog-fetch "opencode-session" (kind callback &optional directory else))
(declare-function opencode-catalog "opencode-session" (kind &optional directory))
(declare-function opencode-session-command "opencode-session" (name arguments &rest keys))
(declare-function drover-items--key "drover-items" (session))
(declare-function opencode-tool-blocks "opencode-blocks" ())
(declare-function opencode-block-data "opencode-blocks" (overlay))
(declare-function opencode-block-calls-p "opencode-blocks" (data tools))
(declare-function opencode-execute-container-p "opencode-blocks" (data))
(declare-function opencode-execute-calls "opencode-blocks" (metadata))
(declare-function opencode-execute-call-name "opencode-blocks" (path))
(declare-function drover-items-table "drover-items" (items &optional faces))
(declare-function drover-items-list-of "drover-items" (session))
(declare-function drover-items-call-whole-p "drover-items" (list ids))
(declare-function drover-items-list-command-p "drover-items" (text))
(declare-function opencode-old-input "opencode-session" (&optional position))
(declare-function drover-items-turn "drover-items" (session number step))
(declare-function drover-items-apply-session "drover-items" (session))
(declare-function opencode-block-at "opencode-blocks" (position))
(declare-function drover-items-quote "drover-items" (session list items))
(defvar drover-prompt-quote-function)
(declare-function drover-remote-items-want "drover-remote-items" (key))

;; Scheduling is drover's, loaded as the user schedules.
(declare-function drover-schedule-load "drover-schedule" ())
(declare-function drover-schedule-buffer-target "drover-schedule" (&optional buffer))
(declare-function drover-schedule-with-events-of "drover-schedule" (target function))
(declare-function drover-schedule-read-when "drover-schedule" (&optional turn))
(declare-function drover-schedule-read-prompt "drover-schedule" ())
(declare-function drover-schedule-enqueue "drover-schedule" (target chosen text))
(declare-function drover-prompt-edit-for "drover-prompt" (session text))
(declare-function drover-prompt-add-context "drover-prompt" (&optional text))
(declare-function drover-prompt-attachment-label "drover-prompt" (label backend data))
(defvar opencode--attachments)
(declare-function opencode--file-uri "opencode-session" (file))
(declare-function opencode--uri-file "opencode-session" (uri))
;; From opencode.el's versions that edit earlier prompts.
(defvar opencode-old-input-function)
(defvar opencode-withdrawn-prompt-function)
;; From opencode.el's versions that show where a session stands.
(defvar opencode-session-summary-function)
;; From opencode.el's versions that send a prompt to wait on a request.
(defvar opencode-send-waits)
(declare-function opencode-session-summary-update "opencode-recap" (&optional buffer))

;;;; The local service

;; The `opencode' backend follows the local OpenCode service alone:
;; another host's OpenCode sessions come from that host's drover, as
;; any of its sessions.  opencode.el runs its hooks for the service
;; whose events they follow, and the code of its other services' buffers
;; works for those: the backend leaves their hooks alone, and runs its
;; operations, called from any buffer, for the local service.

(defun drover-opencode--remote-p ()
  "Return non-nil when the running code works for another OpenCode service.
As opencode.el's hooks do for the services other than the local one."
  (and (fboundp 'opencode-service-remote-p) (opencode-service-remote-p)))

(defun drover-opencode--call-local (function &rest arguments)
  "Call FUNCTION with ARGUMENTS for the local OpenCode service.
Whatever buffer is current, such as the session buffer of another
host's service, where opencode.el would work for that one."
  (if (fboundp 'opencode-call-with-service)
      (apply #'opencode-call-with-service nil function arguments)
    (apply function arguments)))

(defun drover-opencode--here (function)
  "Return FUNCTION made to run for the local OpenCode service."
  (lambda (&rest arguments)
    (apply #'drover-opencode--call-local function arguments)))

(defun drover-opencode--localize (properties)
  "Return PROPERTIES, a plist, its functions made to run for the local service.
See `drover-opencode--here'."
  (cl-loop for (key value) on properties by #'cddr
           nconc (list key (if (and (symbolp value) value (not (eq value t)) (fboundp value))
                               (drover-opencode--here value)
                             value))))

;;;; The OpenCode engine

(defcustom drover-opencode-timeout 20
  "Seconds drover waits for an OpenCode catalog, or a new session, before going on."
  :type 'number
  :group 'drover)

(defcustom drover-opencode-database
  (expand-file-name "opencode/opencode.db" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "OpenCode's session database, which every OpenCode front end writes.
The engine reads when a session last changed there."
  :type 'file
  :group 'drover)

(defcustom drover-opencode-accept-thinking-loss t
  "When non-nil, unattended OpenCode submissions consent to stale-thinking loss.
Scheduled prompts, wrap-ups and `/goal' commands can then continue
without an interactive decision.  The server omits stale thinking for
Claude and retains readable text where the destination supports it.
When nil, those submissions stop when the server detects stale thinking.
Interactive prompts still use their normal preflight and consent checks."
  :type 'boolean
  :group 'drover)

(defun drover-opencode-model (info providers)
  "Return the `drover-model' of INFO, an entry of OpenCode's model catalog.
PROVIDERS is the provider catalog, naming the provider and giving the
default variant (see `opencode-model-default-variant').  Each variant
is (SYMBOL :effort EFFORT), EFFORT the effort it sends as
`opencode-request-effort' reads it, or (SYMBOL) without one; the
engines are those of `drover-model-engines-for'."
  (let* ((provider-id (alist-get 'providerID info))
         (provider (seq-find (lambda (entry) (equal (alist-get 'id entry) provider-id))
                             providers))
         (id (alist-get 'id info)))
    (drover-model-create
     :provider-id provider-id
     :provider-name (alist-get 'name provider)
     :id id
     :name (alist-get 'name info)
     :variants (mapcar (lambda (variant)
                         (cons (intern (alist-get 'id variant))
                               (when-let* ((effort (opencode-request-effort
                                                    (alist-get 'settings variant)
                                                    (alist-get 'body variant))))
                                 (list :effort effort))))
                       (alist-get 'variants info))
     :default-variant (opencode-model-default-variant provider info)
     :engines (drover-model-engines-for provider-id id))))

(defun drover-opencode-model-ref (model &optional variant)
  "Return MODEL, a `drover-model', as an OpenCode model reference.
The reference is ((id . ID) (providerID . PROVIDER)), followed by
\(variant . NAME) when VARIANT, a symbol, is non-nil; nil when MODEL
has no provider."
  (when-let* ((provider (drover-model-provider-id model)))
    `((id . ,(drover-model-id model)) (providerID . ,provider)
      ,@(when variant `((variant . ,(format "%s" variant)))))))

(defun drover-opencode--ref-variant (ref)
  "Return the variant model reference REF names, as a symbol, or nil for none."
  (when-let* ((variant (alist-get 'variant ref))
              (name (format "%s" variant))
              ((not (member name '("" "default")))))
    (intern name)))

(defun drover-opencode--ref-with-variant (ref variant)
  "Return model reference REF naming VARIANT instead, or REF when VARIANT is nil."
  (if variant
      `(,@(assq-delete-all 'variant (copy-alist ref)) (variant . ,(format "%s" variant)))
    ref))

(defun drover-opencode--catalog-models (models providers)
  "Return the `drover-model' records of the MODELS and PROVIDERS catalogs."
  (mapcar (lambda (info) (drover-opencode-model info providers)) models))

(defun drover-opencode--ref-model (ref &optional catalog)
  "Return the `drover-model' named by REF, an OpenCode model reference.
It is the model of CATALOG, a list of `drover-model' records, when
CATALOG has it, else a model carrying only its identifiers and engines,
since a session still runs a model the catalog lost.  Nil when REF
names no model."
  (let-alist ref
    (when (and (stringp .id) (stringp .providerID))
      (or (seq-find (lambda (model)
                      (and (equal (drover-model-provider-id model) .providerID)
                           (equal (drover-model-id model) .id)))
                    catalog)
          (drover-model-create :provider-id .providerID :id .id
                               :engines (drover-model-engines-for .providerID .id))))))

;;;;; Catalogs

(defun drover-opencode--catalog-fetch (kind directory callback)
  "Call CALLBACK with the KIND catalog of DIRECTORY, or with nil.
The catalog comes through opencode.el's cache, which session buffers
share.  CALLBACK gets nil when the catalog does not arrive within
`drover-opencode-timeout' seconds, or when the fetch fails, which is
reported.  It is called once, possibly at once."
  (let ((done nil)
        (timer nil))
    (cl-flet ((finish (catalog)
                (unless done
                  (setq done t)
                  (when timer (cancel-timer timer))
                  ;; Called back from a timer or a process.
                  (drover-with-reporting "OpenCode catalog"
                    (funcall callback catalog)))))
      (setq timer (run-at-time drover-opencode-timeout nil #'finish nil))
      (condition-case err
          (opencode-catalog-fetch kind #'finish directory
                                  (lambda (error)
                                    (opencode-report-error (opencode-error-describe error))
                                    (finish nil)))
        (error (setq done t)
               (cancel-timer timer)
               (signal (car err) (cdr err)))))))

(defun drover-opencode--catalog-wait (kind directory)
  "Return the KIND catalog of DIRECTORY, waiting for it when not cached.
Unlike `opencode-catalog-wait', a catalog that does not arrive within
`drover-opencode-timeout' seconds, or that fails, is nil: the failure
is reported, and the caller goes on without it.  Only commands may wait."
  (let ((result :pending)
        ;; The timer of the fetch ends the wait; this is a safety net.
        (deadline (+ (float-time) drover-opencode-timeout 1)))
    (drover-opencode--catalog-fetch kind directory (lambda (catalog) (setq result catalog)))
    (while (and (eq result :pending) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (eq result :pending) result)))

(defun drover-opencode--catalog-source (directory)
  "Return the models of the OpenCode catalogs of DIRECTORY, or nil.
The model and provider catalogs give names, variants and default
variants, the local service's.  Nil when the model catalog does not
arrive in time.  While `drover-models-at-once' is non-nil they are the
catalogs cached, see `drover-opencode--catalog-at-once'."
  (drover-opencode--call-local
   (lambda ()
     (if drover-models-at-once
         (drover-opencode--catalog-at-once directory)
       (when-let* ((models (drover-opencode--catalog-wait 'model directory)))
         (drover-opencode--catalog-models models (drover-opencode--catalog-wait 'provider directory)))))))

(defvar drover-opencode--awaited (make-hash-table :test #'equal)
  "Locations whose catalogs the model source awaits, normalized, mapped to t.
See `drover-opencode--catalog-at-once'.")

(defun drover-opencode--catalog-at-once (directory)
  "Return the models of the cached OpenCode catalogs of DIRECTORY, or nil.
The model source answers so while `drover-models-at-once' is non-nil,
stale catalogs included, as opencode.el's displays do: one location's
catalog may take long, and the prompt's target picker once waited for
it in every candidate, Vertico computing them anew at each key.  The
catalogs missing or stale are fetched in the background; once neither
is fetched any more, arrived or not, `drover-models-changed' tells the
pickers open.  Without the model catalog, the models are noted on
their way (see `drover-models-coming') while it is fetched."
  (if (not (fboundp 'opencode-catalog-pending-p))
      ;; An opencode.el telling no fetch's end: what it caches only.
      (when-let* ((models (opencode-catalog-ensure 'model directory)))
        (drover-opencode--catalog-models models (opencode-catalog-ensure 'provider directory)))
    (let* ((location (opencode-normalize-directory directory))
           (then (unless (gethash location drover-opencode--awaited)
                   (lambda () (drover-opencode--catalogs-settled location))))
           (models (opencode-catalog-ensure 'model directory then))
           (providers (opencode-catalog-ensure 'provider directory then)))
      (when (and then (drover-opencode--catalogs-pending-p location))
        (puthash location t drover-opencode--awaited))
      (drover-models-coming 'opencode directory
                            (and (null models) (opencode-catalog-pending-p 'model location)))
      (and models (drover-opencode--catalog-models models providers)))))

(defun drover-opencode--catalogs-pending-p (location)
  "Return non-nil while a catalog of LOCATION that models need is fetched."
  (or (opencode-catalog-pending-p 'model location)
      (opencode-catalog-pending-p 'provider location)))

(defun drover-opencode--catalogs-settled (location)
  "Tell the pickers the models of LOCATION, once neither catalog is fetched.
Called as each fetch `drover-opencode--catalog-at-once' awaits settles:
those settling together tell once."
  (drover-with-reporting "OpenCode catalog"
    (when (and (gethash location drover-opencode--awaited)
               (not (drover-opencode--catalogs-pending-p location)))
      (remhash location drover-opencode--awaited)
      (drover-models-changed 'opencode))))

(defun drover-opencode--agents (directory)
  "Return the names of the agents a session in DIRECTORY can run, or nil.
The agent catalog is waited for, as `drover-opencode--catalog-wait' does."
  (when (drover-opencode--catalog-wait 'agent directory)
    (mapcar (lambda (agent) (alist-get 'id agent)) (opencode-primary-agents directory))))

(defun drover-opencode--agents-later (directory callback)
  "Call CALLBACK with the names of the agents a session in DIRECTORY can run.
Or with nil when the agent catalog does not arrive, never waiting (see
`drover-opencode--catalog-fetch').  The engine's :agents-later."
  (drover-opencode--catalog-fetch
   'agent directory
   (lambda (catalog)
     (funcall callback
              (mapcar (lambda (agent) (alist-get 'id agent))
                      (seq-filter #'opencode-agent-selectable-p catalog))))))

;;;;; Defaults

(defun drover-opencode--last-model (&optional catalog directory)
  "Return (MODEL . VARIANT), the last model of the OpenCode service in DIRECTORY.
New opencode.el sessions there start on it (`opencode-last-model'): the
model chosen last in DIRECTORY's project, in any client of the
service, the TUI as much as Emacs, else, for a project that chose
none, the model chosen last anywhere, as the service resolves it in
DIRECTORY.  It is read live
from opencode.el's cache, which `drover-opencode--fetch-defaults' fills
and a choice or an event makes it fetch again, so that a choice made
since the defaults were fetched counts once the service told it;
reading it fetches nothing.  MODEL is resolved against
CATALOG as `drover-opencode--ref-model' does, and kept when CATALOG
lacks it: the service decides what runs.  VARIANT is a symbol, nil for
the model's default; it is dropped only when CATALOG proves MODEL lacks
it.  Nil until the service told it, when it has none, or with an
opencode.el that does not ask it: `drover-opencode--resolve' then tells
the service's default model."
  (when-let* (((fboundp 'opencode-last-model))
              (ref (drover-opencode--call-local #'opencode-catalog 'last directory))
              (model (drover-opencode--ref-model ref catalog)))
    (let ((variant (drover-opencode--ref-variant ref)))
      (cons model
            (and variant
                 (or (not (memq model catalog))
                     (assq variant (drover-model-variants model)))
                 variant)))))

(defun drover-opencode--chosen-variant (model variant directory &optional wait)
  "Return the variant MODEL, a `drover-model' chosen in DIRECTORY, runs with.
VARIANT, a symbol, wins when chosen.  Else it is the variant the service
saved for MODEL there (see `opencode-saved-variant'): the one picked
with it in DIRECTORY's project, else the one chosen with it last
anywhere, as the TUI starts a model it is given; it is dropped when
MODEL, its variants known, lacks it.  Nil runs MODEL's default.  WAIT,
only in a command, waits for the saved variants when not fetched yet."
  (or variant
      (when-let* (((fboundp 'opencode-saved-variant))
                  (ref (drover-opencode-model-ref model))
                  ((progn (when wait (drover-opencode--saved-variants-wait directory)) t))
                  (saved (drover-opencode--call-local #'opencode-saved-variant ref directory))
                  (name (intern saved))
                  ((or (not (drover-model-variants-known model)) (assq name (drover-model-variants model)))))
        name)))

(defun drover-opencode--saved-variants-wait (directory)
  "Wait, in a command, for the variants the service saved for DIRECTORY's models.
A service without them, or one not answering within
`drover-opencode-timeout' seconds, has none, silently."
  (let ((done nil)
        (deadline (+ (float-time) drover-opencode-timeout)))
    (drover-opencode--call-local #'opencode-catalog-fetch 'variants (lambda (_) (setq done t))
                                 directory (lambda (_) (setq done t)))
    (while (and (not done) (< (float-time) deadline))
      (accept-process-output nil 0.05))))

(defun drover-opencode--defaults-from (agents models providers default-model &optional directory)
  "Return the defaults data the catalogs of DIRECTORY give.
AGENTS, MODELS and PROVIDERS are its agent, model and provider
catalogs, and DEFAULT-MODEL the model info a session without a model
runs, or nil.  The plist holds :directory; :agent, the agent a session
without one runs, which the service lists first among those a session
can run; :agents, an alist mapping each agent pinning a model to
\(MODEL . VARIANT); :default-model; and :catalog, the models as `drover-model'
records, against which the last pick is resolved."
  (let ((catalog (drover-opencode--catalog-models models providers)))
    (list :directory directory
          :agent (alist-get 'id (seq-find #'opencode-agent-selectable-p agents))
          :agents (delq nil
                        (mapcar (lambda (agent)
                                  (when-let* ((ref (alist-get 'model agent))
                                              (model (drover-opencode--ref-model ref catalog)))
                                    (cons (alist-get 'id agent)
                                          (cons model (drover-opencode--ref-variant ref)))))
                                agents))
          :default-model (when default-model
                           (let ((model (drover-opencode--ref-model default-model catalog)))
                             (if (memq model catalog)
                                 model
                               (drover-opencode-model default-model providers))))
          :catalog catalog)))

(defun drover-opencode--fetch-defaults (directory callback)
  "Call CALLBACK with the defaults data of new OpenCode sessions in DIRECTORY.
The data is what `drover-opencode--defaults-from' makes of the agent,
model and provider catalogs and of the default model, all asked for
DIRECTORY at once.  A default model that cannot be fetched counts as
unset; a catalog that cannot be fetched is reported by opencode.el, and
CALLBACK is then never called.  The service's last model is fetched
too, into opencode.el's cache, where `drover-opencode--last-model' reads
it live, and so are the variants it saved for models, which
`drover-opencode--chosen-variant' reads; a service without them, or an
opencode.el that does not ask them, has none.  The engine's :defaults."
  (condition-case err
      (let ((pending (+ 4 (if (fboundp 'opencode-last-model) 1 0) (if (fboundp 'opencode-saved-variant) 1 0)))
            agents models providers default-model)
        (cl-flet ((deliver ()
                    (when (zerop (cl-decf pending))
                      ;; Called from a process filter: report rather than signal.
                      (condition-case err
                          (funcall callback (drover-opencode--defaults-from
                                             agents models providers default-model directory))
                        (error (drover-warn "Could not read the OpenCode defaults of %s: %s"
                                            (abbreviate-file-name directory)
                                            (drover-error-message err)))))))
          (opencode-catalog-fetch 'agent (lambda (data) (setq agents data) (deliver)) directory)
          (opencode-catalog-fetch 'model (lambda (data) (setq models data) (deliver)) directory)
          (opencode-catalog-fetch 'provider (lambda (data) (setq providers data) (deliver)) directory)
          (when (fboundp 'opencode-last-model)
            (opencode-catalog-fetch 'last (lambda (_) (deliver)) directory (lambda (_) (deliver))))
          (when (fboundp 'opencode-saved-variant)
            (opencode-catalog-fetch 'variants (lambda (_) (deliver)) directory (lambda (_) (deliver))))
          (opencode-request 'get "/api/model/default"
                            :directory directory :buffer nil
                            :then (lambda (response)
                                    (setq default-model (opencode-request-data response))
                                    (deliver))
                            :else (lambda (_error) (deliver)))))
    (error (drover-warn "Could not ask OpenCode for the defaults of %s: %s"
                        (abbreviate-file-name directory) (drover-error-message err)))))

(defun drover-opencode--resolve (defaults agent model variant)
  "Return the agent, model and variant a new OpenCode session would run.
DEFAULTS is the data of `drover-opencode--fetch-defaults', or nil while
it is fetched; AGENT, MODEL and VARIANT are the explicit choices, nil
when not made.  This is what a new opencode.el session does with them:
the agent chosen, else the default one; the model chosen, else the one
the agent pins, else the service's last model
\(`drover-opencode--last-model'), the model chosen last in the project
of the defaults' directory, in any client of the service, whatever
sessions prompts went to since, else the service's default model.  The
variant chosen wins; else a model chosen runs the variant the service
saved for it (`drover-opencode--chosen-variant'), as the TUI does, else
its own default variant, since the variant an agent pins belongs to the
agent's model; else a pinned model runs its pinned variant, the last
model its own; else the model's default.  The engine's :resolve."
  (let* ((agent (or agent (plist-get defaults :agent)))
         (pin (cdr (assoc agent (plist-get defaults :agents))))
         (pin-model (car pin))
         (last (and (not model) (not pin-model)
                    (drover-opencode--last-model (plist-get defaults :catalog)
                                                 (plist-get defaults :directory))))
         (effective (or model pin-model (car last) (plist-get defaults :default-model)))
         (variant (or variant
                      (and model (drover-opencode--chosen-variant model nil (plist-get defaults :directory)))
                      (and (not model) pin-model (cdr pin))
                      (and (not model) (cdr last))
                      (and effective (drover-model-default-variant effective)))))
    (list :agent agent :model effective :variant variant)))

(defun drover-opencode--last-used ()
  "Return when an OpenCode session last changed, as a float time, or nil.
It is read from `drover-opencode-database', which every OpenCode front
end writes: OpenCode 2 keeps sessions in its `session_v2' table.
Without SQLite support, or before that table exists, the modification
times of the database files stand in.  The engine's :last-used."
  (or (and (fboundp 'sqlite-available-p) (sqlite-available-p)
           (file-readable-p drover-opencode-database)
           (ignore-errors
             (let ((db (sqlite-open drover-opencode-database t)))
               (unwind-protect
                   (when-let* ((ms (caar (sqlite-select
                                          db "select max(time_updated) from session_v2")))
                               ((numberp ms)))
                     (/ ms 1000.0))
                 (sqlite-close db)))))
      (when-let* ((times (delq nil (mapcar #'drover-file-mtime
                                           (list drover-opencode-database
                                                 (concat drover-opencode-database "-wal"))))))
        (apply #'max times))))

(defun drover-opencode--changes (id scope _directory callback)
  "Find the files OpenCode session ID changed, and call CALLBACK with them.
SCOPE is `turn', its last turn, or `session', every turn.  They are the
service's diffs of the snapshots it took of the session's working tree
\(see `opencode-session-diff'), files Git does not track included, and
CALLBACK gets (:files FILES :notes NOTES), or (:failure MESSAGE).  A
file whose patch the service did not make, too large, keeps its counts
of lines; a folder the service stopped listing early is told in the
notes.  The engine's :changes."
  (if (not (fboundp 'opencode-session-diff))
      (funcall callback (list :failure "This opencode.el tells no diff of a session: update it"))
    (opencode-session-diff
     id
     (lambda (data)
       (drover-with-reporting "OpenCode changes"
         (if (eq (car-safe data) :failure)
             (funcall callback data)
           (let ((files nil)
                 (notes nil))
             (dolist (entry data)
               (let-alist entry
                 (cond ((not (stringp .file)))
                       (.more (push (format "The service stopped listing %s early" .file) notes))
                       (t (push (list :file .file
                                      :status (pcase .status
                                                ("added" 'added) ("deleted" 'deleted) (_ 'modified))
                                      :additions (and (natnump .additions) .additions)
                                      :deletions (and (natnump .deletions) .deletions)
                                      :patch (and (stringp .patch) .patch))
                                files)))))
             (funcall callback (list :files (nreverse files) :notes (nreverse notes)))))))
     (eq scope 'session))))

(defun drover-opencode--register-engine ()
  "Register the `opencode' engine and its catalog as a model source."
  (apply #'drover-register-engine 'opencode
         (drover-opencode--localize
          (list :label "OpenCode"
                :defaults #'drover-opencode--fetch-defaults
                :resolve #'drover-opencode--resolve
                :agents #'drover-opencode--agents
                :agents-later #'drover-opencode--agents-later
                :last-used #'drover-opencode--last-used
                :build-agent "build"
                :model-resets-variant t
                :directory #'drover-opencode--directory
                :changes #'drover-opencode--changes
                :received #'drover-opencode--received)))
  (drover-register-model-source 'opencode #'drover-opencode--catalog-source 0))

(drover-opencode--register-engine)

(defun drover-opencode--unregister-engine ()
  "Undo `drover-opencode--register-engine'.
Other front ends may run the engine too, such as agent-shell, whose
model sources then stay, with the engine's label and build agent alone."
  (drover-unregister-model-source 'opencode #'drover-opencode--catalog-source)
  (if (drover-engine-model-sources 'opencode)
      (drover-register-engine 'opencode :label "OpenCode" :build-agent "build")
    (drover-unregister-engine 'opencode)))

;;;; Conversations by identifier

(defun drover-opencode--directory (id then else)
  "Call THEN with the directory OpenCode session ID runs in, as the service tells.
ELSE gets a message when the service has no such session.  The
engine's :directory (see `drover-register-engine')."
  (opencode-session-fetch
   id
   (lambda (info)
     (drover-with-reporting "OpenCode session"
       (let ((directory (alist-get 'directory (alist-get 'location info))))
         (if (and (stringp directory) (not (string-empty-p directory)))
             (funcall then (file-name-as-directory directory))
           (funcall else (format "The service tells no directory of OpenCode session %s"
                                 (drover-bound-line id)))))))
   nil
   (lambda (error)
     (drover-with-reporting "OpenCode session"
       (funcall else (format "No OpenCode session %s: %s" (drover-bound-line id)
                             (opencode-error-describe error)))))))

(defun drover-opencode-resume (id _directory &optional then else)
  "Open OpenCode session ID in the selected window, as the service has it.
The service finds a session by its identifier alone.  THEN gets its
buffer once its transcript is loaded, ELSE a message when the service
cannot open it, which is otherwise reported.  opencode.el follows the
session live as it opens it.  A resumer of `drover-register-resumer'."
  (opencode-session-open-by-id
   id :other-window nil
   :callback (lambda (_info)
               (when then
                 (let ((buffer (current-buffer)))
                   (drover-with-reporting "OpenCode session"
                     (funcall then buffer)))))
   :else (lambda (error)
           (drover-with-reporting "OpenCode session"
             (if else
                 (funcall else (opencode-error-describe error))
               (opencode-report-error (format "No OpenCode session %s: %s" (drover-bound-line id)
                                              (opencode-error-describe error))))))))

;;;; Projects

(defvar drover-opencode--projects nil
  "The service's projects, as `opencode-fetch-projects' last returned them.")

(defvar drover-opencode--projects-fetching nil
  "Non-nil while the projects are being fetched.")

(defvar drover-opencode--projects-stale nil
  "Non-nil when the projects changed during the fetch in progress.")

(defvar drover-opencode--projects-known nil
  "Non-nil once the projects were fetched, which events then keep current.")

(defun drover-opencode--fetch-projects ()
  "Fetch the service's projects, then redraw sessions.
A project change while a fetch is in progress fetches once more after
it, so a burst of changes costs at most two requests."
  (if drover-opencode--projects-fetching
      (setq drover-opencode--projects-stale t)
    (setq drover-opencode--projects-fetching t
          drover-opencode--projects-stale nil)
    (condition-case err
        (opencode-fetch-projects
         (lambda (projects)
           (drover-with-reporting "OpenCode projects"
             (setq drover-opencode--projects projects
                   drover-opencode--projects-known t)
             (drover-opencode--projects-fetched)
             (drover-backend-changed 'opencode)))
         ;; Project names only decorate sessions: keep the previous ones.
         (lambda (_error)
           (drover-with-reporting "OpenCode projects"
             (drover-opencode--projects-fetched))))
      (error (setq drover-opencode--projects-fetching nil)
             (signal (car err) (cdr err))))))

(defun drover-opencode--projects-fetched ()
  "Note the end of a projects fetch, fetching again when they changed meanwhile."
  (setq drover-opencode--projects-fetching nil)
  (when drover-opencode--projects-stale
    (drover-opencode--fetch-projects)))

(defun drover-opencode--projects-changed (event)
  "Follow EVENT, after which the projects may have changed.
A `project.updated' event carries its project whole, which replaces the
one of the same identifier without a request: each request starts a
process, which may hold Emacs for as long as the system takes to start
it.  The projects are fetched again when they were never fetched, while
a fetch is under way, after an event without a whole project, and after
`server.connected', after which changes missed while disconnected are
fetched like the registry is.  Another host's service's projects are
that host's drover's."
  (drover-with-reporting "OpenCode events"
    (unless (drover-opencode--remote-p)
      (drover-opencode--projects-changed-here event))))

(defun drover-opencode--projects-changed-here (event)
  "Follow EVENT of the local service, as `drover-opencode--projects-changed'."
  (let ((project (and (equal (alist-get 'type event) "project.updated")
                      (alist-get 'data event))))
    (if (and drover-opencode--projects-known
             (not drover-opencode--projects-fetching)
             (drover-opencode--whole-project-p project))
        (drover-opencode--project-updated project)
      (drover-opencode--fetch-projects))))

(defun drover-opencode--whole-project-p (project)
  "Return non-nil when PROJECT, of an event, holds what names sessions."
  (and (drover-json-object-p project)
       (stringp (alist-get 'id project))
       (stringp (alist-get 'canonical project))
       (listp (alist-get 'sandboxes project))
       (seq-every-p #'stringp (alist-get 'sandboxes project))
       (let ((name (alist-get 'name project)))
         (or (null name) (stringp name)))))

(defun drover-opencode--project-naming (project)
  "Return what of PROJECT names sessions, to compare."
  (list (alist-get 'id project) (alist-get 'name project)
        (alist-get 'canonical project) (alist-get 'sandboxes project)))

(defun drover-opencode--project-updated (project)
  "Take PROJECT, which an event sent whole, among the projects.
Sessions are drawn again only when what names them changed."
  (let* ((id (alist-get 'id project))
         (old (seq-find (lambda (known) (equal (alist-get 'id known) id))
                        drover-opencode--projects)))
    (unless (and old (equal (drover-opencode--project-naming old)
                            (drover-opencode--project-naming project)))
      ;; A new list: records compare the projects they were made of by `eq'.
      (setq drover-opencode--projects
            (if old
                (mapcar (lambda (known) (if (eq known old) project known)) drover-opencode--projects)
              (append drover-opencode--projects (list project))))
      (drover-backend-changed 'opencode))))

(defun drover-opencode--project-name (project-id directory)
  "Return the name of the project with PROJECT-ID or containing DIRECTORY, or nil."
  (when-let* ((project (or (and project-id
                                (seq-find (lambda (project) (equal (alist-get 'id project) project-id))
                                          drover-opencode--projects))
                           (and directory
                                (opencode-project-for-directory drover-opencode--projects directory))))
              ;; `opencode-project-name' needs one of them.
              ((or (alist-get 'name project) (stringp (alist-get 'canonical project))))
              (name (opencode-project-name project))
              ((not (string-empty-p name))))
    name))

;;;; Sessions

(defun drover-opencode--background (entry)
  "Return the work the ended turn of registry ENTRY left running, or nil.
Its background jobs, oldest first, one line each: a job's title, else
its description or command, else its kind.  None while a turn runs or
waits for the user: its jobs are then that turn's work.  opencode.el
tells the status of the turn alone (see `opencode-state-status'); one
older than this drover tells jobs as work, which leaves the session
working, its work told all the same."
  (unless (or (plist-get entry :running) (plist-get entry :requests))
    (seq-keep (lambda (job)
                (seq-some (lambda (key)
                            (let ((value (alist-get key job)))
                              (and (stringp value) (not (string-blank-p value))
                                   (drover-bound-line value))))
                          '(title description command kind)))
              (plist-get entry :jobs))))

(defconst drover-opencode--shell-timeout 120
  "Seconds the service's shell tool gives a command in the foreground by default.
Its DEFAULT_TIMEOUT_MS, which a timeout of 0 falls back to too.")

(defvar drover-opencode--shell-calls (make-hash-table :test #'equal)
  "The calls that started shell commands, read from the database, by shell ID.
Each value is a plist of :id, :command, :started and :timeout, (:none)
for a command without a timeout of its own, or (:missing TIME) for one
whose call was not found at TIME.")

(defconst drover-opencode--shell-call-retry 30
  "Seconds after which a call not found in the database is looked for again.")

(defun drover-opencode--shell-call (session-id job)
  "Return the call of OpenCode's session SESSION-ID that started shell JOB.
A plist of :id, :command, :started and :timeout, as :shell-calls
returns them, read once from `drover-opencode-database': the tool's
part naming the shell's identifier in its metadata, among the messages
of the hour before the job.  Nil for a command run in the background,
which has no timeout, or whose call is not in the database."
  (let* ((id (or (alist-get 'shellID job) (alist-get 'id job)))
         (known (gethash id drover-opencode--shell-calls)))
    (cond
     ((not (stringp id)) nil)
     ((eq (car known) :none) nil)
     ((and (eq (car known) :missing) (> (cadr known) (- (float-time) drover-opencode--shell-call-retry)))
      nil)
     ((and known (not (eq (car known) :missing))) known)
     ((not (and (fboundp 'sqlite-available-p) (sqlite-available-p)
                (stringp drover-opencode-database) (file-readable-p drover-opencode-database)))
      nil)
     (t
      (let* ((started (alist-get 'started (alist-get 'time job)))
             (ms (if (numberp started) started (* 1000 (float-time))))
             (row (ignore-errors
                    (let ((db (sqlite-open drover-opencode-database t)))
                      (unwind-protect
                          (car (sqlite-select
                                db (concat "SELECT p.data FROM session_message m JOIN session_part p ON p.message_id = m.id "
                                           "WHERE m.session_id = ?1 AND m.time_created BETWEEN ?2 AND ?3 "
                                           "AND p.type = 'tool' AND json_extract(p.data, '$.state.metadata.shellID') = ?4 "
                                           "LIMIT 1")
                                (list session-id (- ms 3600000) (+ ms 60000) id)))
                        (sqlite-close db)))))
             (data (and (stringp (car row))
                        (ignore-errors (json-parse-string (car row) :object-type 'alist :null-object nil
                                                          :false-object nil))))
             (input (alist-get 'input (alist-get 'state data)))
             (time (alist-get 'time data))
             (begun (or (alist-get 'ran time) (alist-get 'created time) started))
             (call (cond
                    ((null data) (list :missing (float-time)))
                    ((or (alist-get 'background input) (not (numberp begun))) (list :none))
                    (t (let ((timeout (alist-get 'timeout input)))
                         (list :id id
                               :command (drover-bound-line (format "%s" (or (alist-get 'command input)
                                                                            (alist-get 'command job) ""))
                                                           200)
                               :started (/ begun 1000.0)
                               :timeout (if (and (numberp timeout) (> timeout 0))
                                            (/ timeout 1000.0)
                                          drover-opencode--shell-timeout)))))))
        (puthash id call drover-opencode--shell-calls)
        (and (not (memq (car call) '(:none :missing))) call))))))

(defun drover-opencode--shell-calls (session)
  "Return the shell commands SESSION runs that its calls gave a timeout.
The service runs a command in the foreground until the timeout its call
gave, or its default, then moves it to the background, where it runs on
as a job: each of SESSION's shell jobs whose call was not run in the
background from the start (see `drover-opencode--shell-call').  The
backend's :shell-calls."
  (let ((id (drover-session-id session)))
    (when (> (hash-table-count drover-opencode--shell-calls) 500)
      (clrhash drover-opencode--shell-calls))
    (seq-keep (lambda (job)
                (and (equal (alist-get 'kind job) "shell")
                     (drover-opencode--shell-call id job)))
              (plist-get (opencode-state-get id) :jobs))))

(defun drover-opencode--detail (entry status &optional background)
  "Return one line on STATUS, the status of registry ENTRY, or nil.
BACKGROUND is the work its ended turn left running, which the line
tells unless STATUS tells more (see `drover-background-detail')."
  (pcase status
    ('failed (plist-get entry :error))
    ((or 'done 'idle) (drover-background-detail background))
    ('retrying
     (when-let* ((retry (plist-get entry :retry)))
       (drover-retry-detail (plist-get retry :attempt) (plist-get retry :at) (plist-get retry :message))))))

(defun drover-opencode--run (entry directory)
  "Return what registry ENTRY runs, as arguments of `drover-session-create'.
They are its model, compact, the effort it runs, dimmed when the model's
default, its provider, and its context, as opencode.el's mode line
shows them, read in the cached catalogs of DIRECTORY: none is fetched
here.  Until they arrive, the model is its identifier, and what needs
them nil; `drover-opencode--catalog-changed' redraws once they do.  The
context size is the one the registry knows, the service's estimate
after a compaction until the next step measures it:
`drover-opencode--prefetch' asks for the others."
  (let* ((ref (plist-get entry :model))
         (directory (or directory default-directory))
         (provider-id (alist-get 'providerID ref))
         (effort (and ref (opencode-variant-display ref directory)))
         (tokens (plist-get entry :context))
         (usage (and ref tokens (opencode-context-usage tokens ref directory))))
    (list :model (and ref (or (opencode-model-display ref directory) (alist-get 'id ref)))
          :effort (and effort (substring-no-properties effort))
          :effort-default (and effort (not (drover-opencode--ref-variant ref)))
          :provider (when-let* ((provider (and provider-id
                                               (opencode-provider-display provider-id directory))))
                      (substring-no-properties provider))
          :provider-name (and provider-id
                              (or (alist-get 'name (opencode-provider-info provider-id directory))
                                  provider-id))
          :context-tokens tokens
          :context-estimated (plist-get entry :context-estimated)
          :context-limit (plist-get usage :limit)
          :context-tier (plist-get usage :tier))))

(defun drover-opencode--session (entry)
  "Return the `drover-session' of `opencode-state' registry ENTRY.
Its directory is spelt as Emacs spells one, as the other backends' are:
the service upcases a drive's letter, which Emacs writes lower case, so
that one directory is one string; opencode.el spells it as the service
does again whenever it is sent."
  (let ((directory (plist-get entry :directory))
        (status (opencode-state-status entry))
        (background (drover-opencode--background entry))
        (cache (opencode-state-cache (plist-get entry :id))))
    (apply #'drover-session-create
           :backend 'opencode
           :id (plist-get entry :id)
           :engine 'opencode
           :engine-id (plist-get entry :id)
           :title (plist-get entry :title)
           :directory (and directory (file-name-as-directory directory))
           :project (drover-opencode--project-name (plist-get entry :project-id) directory)
           :branch (and directory (drover-git-branch directory))
           :parent (plist-get entry :parent-id)
           :status status
           :requests (mapcar (lambda (request)
                               (list :kind (plist-get request :kind)
                                     :summary (plist-get request :summary)
                                     :id (plist-get request :id)))
                             (plist-get entry :requests))
           :since (opencode-state-since entry)
           ;; Its turns' activity, as every engine's: not a rename nor a model chosen.
           :updated (if (fboundp 'opencode-state-activity)
                        (opencode-state-activity entry)
                      (plist-get entry :updated))
           :created (plist-get entry :created)
           :agent (plist-get entry :agent)
           ;; Plain until the agent catalog arrives, which redraws.
           :agent-display (when-let* ((agent (plist-get entry :agent)))
                            (or (opencode-agent-display agent directory) agent))
           :detail (drover-opencode--detail entry status background)
           :background background
           :cache-expires (plist-get cache :expires)
           :cache-ttl (plist-get cache :ttl)
           :cache-tokens (plist-get cache :tokens)
           :cache-prompt-tokens (plist-get cache :prompt-tokens)
           :archived (plist-get entry :archived)
           (drover-opencode--run entry directory))))

(defvar drover-opencode--made nil
  "The records the registry's entries made, as (LAYOUT . TABLE), or nil.
TABLE maps session IDs to (INPUTS . RECORD), INPUTS what RECORD was
made of (see `drover-opencode--inputs'); LAYOUT is that of
`drover-session' then.  OpenCode reports many changes without telling
which sessions changed, which lists them all anew: thousands of records
were made each time, displays of models and agents included, most the
same as before.")

;; Records of the version of this file loaded before are made anew.
(setq drover-opencode--made nil)

(defvar opencode-catalog-generation)

(defun drover-opencode--inputs (entry)
  "Return what the record of registry ENTRY is made of, as a vector.
ENTRY, its prompt cache, the service's projects, the branch of its
directory, and how many times catalogs changed, which displays of
models, providers and agents read."
  (let ((directory (plist-get entry :directory)))
    (vector entry
            (opencode-state-cache (plist-get entry :id))
            drover-opencode--projects
            (and directory (drover-git-branch directory))
            (bound-and-true-p opencode-catalog-generation))))

(defun drover-opencode--listed (entry)
  "Return the `drover-session' of registry ENTRY, as made before when it can be.
A record made of the same inputs (see `drover-opencode--inputs') is
the same record."
  (unless (and drover-opencode--made
               (drover-layout-matches-p (car drover-opencode--made)))
    (setq drover-opencode--made (cons (drover-layout 'drover-session)
                                      (make-hash-table :test #'equal))))
  (let* ((table (cdr drover-opencode--made))
         (id (plist-get entry :id))
         (made (gethash id table))
         (inputs (car-safe made))
         (directory (plist-get entry :directory)))
    ;; Compared before a vector of inputs is made: listing thousands of
    ;; sessions, most are the same.
    (if (and (vectorp inputs)
             (= (length inputs) 5)
             (eq (aref inputs 2) drover-opencode--projects)
             (eql (aref inputs 4) (bound-and-true-p opencode-catalog-generation))
             (eq (aref inputs 1) (opencode-state-cache id))
             (equal (aref inputs 3) (and directory (drover-git-branch directory)))
             (or (eq (aref inputs 0) entry) (equal (aref inputs 0) entry)))
        (cdr made)
      (let ((record (drover-opencode--session entry)))
        (puthash id (cons (drover-opencode--inputs entry) record) table)
        record))))

(defvar drover-opencode--hiding (make-hash-table :test #'equal)
  "Sessions above subagents left out with an archived session, a hash table.
It maps the IDs of the sessions on the way from such a subagent up to
the archived session, that one included, to t.  Whether the subagent
is left out changes with them: restored or deleted (see
`drover-opencode--updated').")

(defun drover-opencode--archived-above (entry)
  "Return the ID of the archived session registry ENTRY goes with, or nil.
The service archives a session alone: its subagents, unarchived, stay
among the sessions in use while their parent leaves them, in lists at
the top of trees of their own.  A subagent goes with the archived
session above it, at any depth, into the archive, as an archived
session goes there whether or not its buffer is open (see
`drover-archived-sessions').  A parent the registry does not hold,
deleted or never fetched, archives nothing.  The sessions on the way
are noted in `drover-opencode--hiding'."
  (when (plist-get entry :parent-id)
    (let ((current entry)
          (way nil)
          (found nil))
      (while current
        (let ((id (plist-get current :id)))
          (cond ((member id way)
                 (setq current nil))
                ((and way (plist-get current :archived))
                 (setq found id current nil))
                (t
                 (push id way)
                 (setq current (when-let* ((parent (plist-get current :parent-id)))
                                 (opencode-state-get parent)))))))
      (when found
        (dolist (id (cons found (cdr (reverse way))))
          (puthash id t drover-opencode--hiding)))
      found)))

(defun drover-opencode--sessions ()
  "Return the sessions of the `opencode-state' registry.
The subagents of an archived session are left out, as it is (see
`drover-opencode--archived-above').  The records of sessions gone are
forgotten."
  (clrhash drover-opencode--hiding)
  (let ((records (delq nil (mapcar (lambda (entry)
                                     (unless (drover-opencode--archived-above entry)
                                       (drover-opencode--listed entry)))
                                   (opencode-state-sessions)))))
    (when-let* ((table (cdr drover-opencode--made))
                ((> (hash-table-count table) (length records))))
      (let ((listed (make-hash-table :test #'equal :size (length records))))
        (dolist (record records)
          (puthash (drover-session-id record) t listed))
        (maphash (lambda (id _) (unless (gethash id listed) (remhash id table))) table)))
    records))

(defun drover-opencode--session-by-id (id)
  "Return the session ID of the `opencode-state' registry, or nil.
It is nil for a session `opencode-state-sessions' leaves out, as an
archived one: whether it does, it alone tells, an archived session's
buffer keeping it there in some versions; and for the subagent of an
archived session (see `drover-opencode--archived-above').  The
backend's :session, which drover calls for each session the registry
reports changed: a registry of thousands of sessions is then not listed
whole on every change."
  (when-let* ((entry (opencode-state-get id))
              ((or (not (plist-get entry :archived))
                   (memq entry (opencode-state-sessions))))
              ((not (drover-opencode--archived-above entry))))
    (drover-opencode--listed entry)))

(defun drover-opencode--archived-session (id)
  "Return the record of session ID the registry holds, archived or not, or nil.
The registry keeps an archived session while events concern it, as
those of a turn going on once it was archived, which `:session' leaves
out.  The backend's :archived-session (see `drover-find-archived')."
  (when-let* ((entry (opencode-state-get id)))
    (drover-opencode--listed entry)))

(defun drover-opencode--prefetch (sessions)
  "Ask the registry for the context size of SESSIONS, which a view shows.
The registry knows the size of a session it saw take a step, but not of
one it loaded: `opencode-state-context' fetches that in the background,
a few at a time, the first time it is asked, and runs
`opencode-state-updated-functions' once it arrives, which redraws.  It
costs nothing for a size known, being fetched, or that failed, and
asks nothing for a session the registry does not hold, as an older one.
Asking for every session of the registry, a hundred, would fetch the
sizes of sessions nobody looks at.  The backend's :prefetch."
  (dolist (session sessions)
    (opencode-state-context (drover-session-id session))))

;;;; Older sessions

(defun drover-opencode--info-entry (info)
  "Return a registry entry made from session INFO, as the service describes it.
The entry has what INFO tells, as `opencode-state-get' describes
entries: no running execution, request or retry, which only the
registry follows."
  (let-alist info
    (list :id .id :title .title
          :directory (and .location.directory (opencode-normalize-directory .location.directory))
          :project-id .projectID :parent-id .parentID :agent .agent :model .model
          :running nil :retry nil :requests nil
          :outcome (and (stringp .outcome) (intern .outcome)) :error nil
          :idle (opencode-time-seconds .time.idle)
          :viewed (opencode-time-seconds .time.viewed)
          :archived (opencode-time-seconds .time.archived)
          :created (opencode-time-seconds .time.created)
          :updated (opencode-time-seconds .time.updated)
          :started nil)))

(defun drover-opencode--fetch (archived what callback)
  "Fetch every session of every project, ARCHIVED or not, for CALLBACK.
CALLBACK receives `drover-session' records, mapped as registry entries
are; their status is what the service tells of them, idle unless a
turn ended unseen.  The service pages the list; the pages are fetched
one after the other, never waiting.  A failure is reported, naming
WHAT was fetched, and CALLBACK not called."
  ;; Listed from the home directory, as `opencode-list-all-sessions'
  ;; does: no project scopes the list.
  (let ((default-directory (expand-file-name "~/")))
    (opencode-fetch-sessions
     `((archived . ,(if archived "true" "false")))
     (lambda (infos)
       (drover-with-reporting (format "OpenCode %s sessions" what)
         (funcall callback (mapcar (lambda (info)
                                     (drover-opencode--session (drover-opencode--info-entry info)))
                                   infos))))
     (lambda (error)
       (drover-with-reporting (format "OpenCode %s sessions" what)
         (drover-message "Drover: cannot fetch %s OpenCode sessions: %s"
                         what (opencode-error-describe error)))))))

(defun drover-opencode--history (callback)
  "Fetch every unarchived session of every project, and call CALLBACK with them.
The subagents of archived sessions are left out, as they go with them:
see `drover-opencode--archived-above'.  See `drover-opencode--fetch'.
The backend's :history."
  (drover-opencode--fetch nil "older"
                          (lambda (sessions)
                            (funcall callback
                                     (seq-remove (lambda (session)
                                                   (drover-opencode--archived-above
                                                    (list :id (drover-session-id session)
                                                          :parent-id (drover-session-parent session))))
                                                 sessions)))))

(defvar drover-opencode--archived-ids nil
  "Identifiers of the sessions last fetched as archived, a hash table, or nil.
One the registry then tells restored leaves the archived sessions lists
show (see `drover-opencode--left-archive').")

(defun drover-opencode--archived (callback)
  "Fetch every archived session of every project, and call CALLBACK with them.
Their records tell when they were archived.  The subagents of archived
sessions the service lists unarchived, which lists of the sessions in
use leave out (see `drover-opencode--archived-above'), come with them,
from the registry.  See `drover-opencode--fetch'.  The backend's
:archived."
  (drover-opencode--fetch t "archived"
                          (lambda (sessions)
                            (let ((ids (make-hash-table :test #'equal :size (length sessions))))
                              (dolist (session sessions)
                                (puthash (drover-session-id session) t ids))
                              (setq drover-opencode--archived-ids ids)
                              (funcall callback
                                       (append sessions
                                               (seq-keep #'drover-opencode--archived-with
                                                         (seq-remove (lambda (entry) (gethash (plist-get entry :id) ids))
                                                                     (opencode-state-sessions)))))))))

(defun drover-opencode--archived-with (entry)
  "Return the record of registry ENTRY, archived with the session above it, or nil.
Nil unless it goes with an archived session (see
`drover-opencode--archived-above'); its record then tells it archived
when that session was, as drover tells the subagents it archives with
their parents, so that lists dim it and it is restored with it."
  (when-let* ((above (drover-opencode--archived-above entry))
              (record (drover-opencode--listed entry)))
    (let ((copy (drover-copy-record record)))
      (setf (drover-session-archived copy) (or (plist-get (opencode-state-get above) :archived) t))
      copy)))

(defun drover-opencode--left-archive (id)
  "Forget session ID among the archived ones fetched, once restored.
ID nil stands for every session fetched as archived.  opencode.el
restores an archived session as it sends to it, telling the registry,
which runs `opencode-state-updated-functions'; the service's event
fetches the archived sessions again later (see
`drover-opencode--sessions-moved').  A session the registry does not
hold tells nothing."
  (when-let* ((ids (and (drover-fetch-wanted-p 'archived) drover-opencode--archived-ids)))
    (dolist (id (if id (list id) (hash-table-keys ids)))
      (when-let* (((gethash id ids))
                  (entry (opencode-state-get id))
                  ((not (plist-get entry :archived))))
        (remhash id ids)
        (drover-archived-left 'opencode id)))))

(defvar drover-opencode--refetch-timer nil
  "Timer fetching again the older and archived sessions wanted.")

(defun drover-opencode--refetch ()
  "Fetch again the older and archived sessions wanted, if any.
See `drover-fetch-wanted-p'."
  (drover-with-reporting "OpenCode fetch"
    (setq drover-opencode--refetch-timer nil)
    (when (drover-fetch-wanted-p 'history)
      (drover-history-fetch 'opencode))
    (when (drover-fetch-wanted-p 'archived)
      (drover-archived-fetch 'opencode))))

(defun drover-opencode--sessions-moved (_event)
  "Fetch the older and archived sessions again, after _EVENT, if wanted.
_EVENT archived, restored or deleted a session, which moves it between
the lists the service gives, or reconnected the event stream, after
which events may have been missed.  Archiving a selection sends a burst
of events: they are fetched again once, half a second after the last.
Another host's service's events are that host's drover's."
  (drover-with-reporting "OpenCode events"
    (when (and (or (drover-fetch-wanted-p 'history) (drover-fetch-wanted-p 'archived))
               (not (drover-opencode--remote-p)))
      (when (timerp drover-opencode--refetch-timer)
        (cancel-timer drover-opencode--refetch-timer))
      (setq drover-opencode--refetch-timer (run-at-time 0.5 nil #'drover-opencode--refetch)))))

(defun drover-opencode--session-deleted (event)
  "Note that the service deleted the session EVENT tells, for good.
Whatever asked it to: drover, opencode.el, another client of the
service or a phone through this host's relay.  What drover keeps of
the conversation goes with it (see `drover-note-deleted').  A session
of another host's service is that host's drover's."
  (drover-with-reporting "OpenCode events"
    (unless (drover-opencode--remote-p)
      (when-let* ((id (alist-get 'sessionID (alist-get 'data event)))
                  ((stringp id)))
        (drover-note-deleted (cons 'opencode id))))))

;;;; Prompts the user sent, from every client

;; The service tells each prompt its sessions take, whichever client
;; sent it: opencode.el's buffers and drover's prompt, OpenCode's TUI,
;; web app or CLI.  The backend tells drover those of the user's (see
;; `drover-note-user-prompt'), by their identifiers, and drover's prompt
;; and the buffers tell none (:prompts-told): what drover submitted for
;; an agent, a schedule or another host carries
;; `drover-opencode-submitted-metadata', and is left out; another host's
;; prompt its user wrote is told by this host's remote layer.  The
;; event stream replays nothing once it comes back: the prompts it may
;; have missed are read from the service then, and before an agent's
;; draft goes (:user-prompts, see `drover-drafts-catch-up').

(defconst drover-opencode-prompts-read 30
  "Messages of a session read at most, newest first, for the prompts drover missed.")

(defun drover-opencode--submitted-p (metadata)
  "Return non-nil when METADATA, a prompt's, says drover submitted it.
For an agent, a schedule or another host (see
`drover-opencode-submitted-metadata')."
  (and (listp metadata)
       (eq (alist-get 'submitted (alist-get 'drover metadata)) t)))

(defun drover-opencode--prompt-enqueued (event)
  "Tell drover of the prompt of the user's EVENT, `session.inbox.enqueued', tells.
Whichever client sent it; not one drover submitted, nor one of another
host's service, which that host's drover tells."
  (drover-with-reporting "OpenCode prompts"
    (unless (drover-opencode--remote-p)
      (let* ((data (alist-get 'data event))
             (item (alist-get 'item data))
             (payload (alist-get 'payload item))
             (session (alist-get 'sessionID data))
             (id (alist-get 'inboxID data))
             (text (alist-get 'text payload)))
        (when (and (equal (alist-get 'type item) "user")
                   (stringp session) (stringp id) (stringp text)
                   (not (drover-opencode--submitted-p (alist-get 'metadata payload))))
          (drover-note-user-prompt (cons 'opencode session) text
                                   (or (opencode-time-seconds (alist-get 'created event)) (float-time))
                                   id))))))

(defun drover-opencode--prompts-missed (_event)
  "Tell the prompts the service took while its events did not come.
Those of the sessions whose drafts wait for the user (see
`drover-drafts-catch-up-waiting'), once the stream is connected again."
  (drover-with-reporting "OpenCode prompts"
    (unless (drover-opencode--remote-p)
      (when (featurep 'drover-drafts)
        (drover-drafts-catch-up-waiting 'opencode)))))

(defun drover-opencode--user-prompts (session since callback)
  "Read the prompts of the user's SESSION took at SINCE or after.
Then call CALLBACK once with them, each a plist of :id, :time and
:text, newest first, or with nil when the service did not tell them.
Among the session's last `drover-opencode-prompts-read' messages, those
drover submitted left out.  The backend's :user-prompts."
  (let ((called nil))
    (cl-flet ((answer (prompts)
                (unless called
                  (setq called t)
                  (drover-with-reporting "OpenCode prompts"
                    (funcall callback prompts)))))
      (condition-case nil
          (opencode-request
           'get (format "/api/session/%s/message" (url-hexify-string (drover-session-id session)))
           :directory (drover-session-directory session) :buffer nil
           :query `((limit . ,drover-opencode-prompts-read) (order . "desc"))
           :then (lambda (response)
                   (answer
                    (seq-keep (lambda (message)
                                (let ((id (alist-get 'id message))
                                      (text (alist-get 'text message))
                                      (time (opencode-time-seconds (alist-get 'created (alist-get 'time message)))))
                                  (and (equal (alist-get 'type message) "user")
                                       (stringp id) (stringp text) time (>= time since)
                                       (not (drover-opencode--submitted-p (alist-get 'metadata message)))
                                       (list :id id :time time :text text))))
                              (let ((data (opencode-request-data response)))
                                (and (listp data) data)))))
           :else (lambda (_error) (answer nil)))
        (error (answer nil))))))

(defconst drover-opencode--moving-events
  '("session.archived" "session.unarchived" "session.deleted" "server.connected")
  "Events after which the older and archived sessions are fetched again.")

;;;; Changes

(defun drover-opencode--updated (id)
  "Report a change of session ID to drover, a restore from the archive included.
The subagents below ID are reported too when ID may take them into the
archive or out of it (see `drover-opencode--archived-above'): when it
is archived, or on the way from them to an archived session, its
change then maybe a restore or a deletion.  A session of another host's
service is that host's drover's to report."
  (drover-with-reporting "OpenCode changes"
    (unless (drover-opencode--remote-p)
      (drover-opencode--updated-here id))))

(defun drover-opencode--updated-here (id)
  "Report a change of session ID of the local service.
As `drover-opencode--updated' does."
  (drover-opencode--left-archive id)
  (drover-backend-changed 'opencode id)
  (when (and id (or (gethash id drover-opencode--hiding)
                    (plist-get (opencode-state-get id) :archived)))
    ;; Noted again as the subagents are looked at, if still on the way.
    (remhash id drover-opencode--hiding)
    (dolist (entry (opencode-state-descendants id))
      (drover-backend-changed 'opencode (plist-get entry :id)))))

(defun drover-opencode--catalog-changed (_kind _directory)
  "Report that sessions may read otherwise, now that a catalog changed.
Names, icons, efforts and context sizes come from a location's
catalogs, which opencode.el fetches the first time they are asked for,
and fetches again once an event or a reconnection made it forget them.
For `opencode-catalog-changed-functions'; another host's service's
catalogs show in no session of this backend."
  (drover-with-reporting "OpenCode changes"
    (unless (drover-opencode--remote-p)
      (drover-backend-changed 'opencode))))

(defvar drover-opencode--answering nil
  "Non-nil while the backend answers a request for another host (see :answer).")

(defun drover-opencode--handed-back (kind)
  "Note that the session of the current buffer has its turn back, given as KIND.
For `opencode-handed-back-functions': KIND `permission' or `question' is
an answer, given in this buffer or in place, from another; the buffer
of the selected window, the user's acting from it, goes with it when it
is a session buffer.  A prompt or a command is sent from this buffer.
In a buffer of another host's service, the session is the one drover's
remote layer tells the buffer shows, else, for an answer given from
another buffer, the one that buffer shows, as a parent's whose subagent
asked.  An answer another host gives here is that host's (see
`drover-opencode--answer')."
  (drover-with-reporting "OpenCode turn handed back"
    (unless drover-opencode--answering
      (let* ((acting (window-buffer (selected-window)))
             (other (and (not (eq acting (current-buffer)))
                         (with-current-buffer acting
                           (derived-mode-p 'opencode-session-mode))
                         acting))
             (session (if (drover-opencode--remote-p)
                          (or (drover-session-at-point t)
                              (and other (with-current-buffer other (drover-session-at-point t))))
                        (drover-opencode--buffer-session))))
        (when session
          (drover-note-handed-off session (if (memq kind '(permission question)) 'answer 'prompt)
                                  'front-end other))))))

(defun drover-opencode--input-sent (_kind text start)
  "Note TEXT, input the user sent from the current session buffer at START.
For `opencode-input-sent-functions', in the command that sent it; a
session of another host's service is that host's drover's."
  (drover-with-reporting "OpenCode input sent"
    (unless (drover-opencode--remote-p)
      (when-let* ((session (drover-opencode--buffer-session)))
        (drover-note-sent-text session text (current-buffer) start)))))

(defun drover-opencode--start ()
  "Follow the registry, session buffers, catalogs and projects; bootstrap it.
The registry does not change when a session's buffer opens or closes,
yet views show which sessions are open, nor when a catalog arrives,
yet views show what sessions run by their catalogs."
  (add-hook 'opencode-state-updated-functions #'drover-opencode--updated)
  (add-hook 'opencode-session-buffer-functions #'drover-opencode--updated)
  (add-hook 'opencode-catalog-changed-functions #'drover-opencode--catalog-changed)
  (add-hook 'opencode-handed-back-functions #'drover-opencode--handed-back)
  (add-hook 'opencode-input-sent-functions #'drover-opencode--input-sent)
  (opencode-events-register "project.updated" #'drover-opencode--projects-changed)
  (opencode-events-register "server.connected" #'drover-opencode--projects-changed)
  (dolist (type drover-opencode--moving-events)
    (opencode-events-register type #'drover-opencode--sessions-moved))
  (opencode-events-register "session.deleted" #'drover-opencode--session-deleted)
  ;; A bootstrap with no session runs no update hook, yet ends the wait.
  (opencode-state-ensure (lambda () (drover-backend-changed 'opencode)))
  (drover-opencode--fetch-projects))

;;;; Actions

(defun drover-opencode--open (session other-window)
  "Display SESSION, in another window when OTHER-WINDOW is non-nil.
A session without a buffer is fetched first; it is then shown from the
window selected when it was asked for, without taking the selection
back if the user moved on meanwhile."
  (let ((id (drover-session-id session))
        (window (selected-window)))
    (if (buffer-live-p (gethash id opencode-session-buffers))
        (opencode-session-open-by-id id :other-window other-window)
      (opencode-session-fetch
       id (lambda (info)
            (if (or (eq (selected-window) window) (not (window-live-p window)))
                (opencode-session-open info :other-window other-window)
              (with-selected-window window
                (opencode-session-open info :other-window other-window))))
       (drover-session-directory session)))))

(defun drover-opencode--buffer (session)
  "Return the live buffer of SESSION, or nil."
  (let ((buffer (gethash (drover-session-id session) opencode-session-buffers)))
    (and (buffer-live-p buffer) buffer)))

(defun drover-opencode--respond (session)
  "Answer the oldest request of SESSION from the current window.
Its buffer is not shown: the request's menu tells the session and what
it asks, and the buffer, opened in the background if need be, records
the answer."
  (opencode-respond-session (drover-session-id session) nil t))

(defun drover-opencode--else (else)
  "Return ELSE as opencode.el calls it, with an `opencode-error', or nil.
ELSE gets the error's description, as drover's backends give a refusal."
  (and else (lambda (error) (funcall else (opencode-error-describe error)))))

(defun drover-opencode--interrupt (session &optional then else)
  "Stop the running turn of SESSION; call THEN once done, ELSE if refused.
THEN is called whether a turn ran still or had ended; ELSE gets the
refusal's description, which opencode.el otherwise reports.  The
backend's :interrupt, which confirms (:interrupt-confirms)."
  (opencode-session-interrupt (drover-session-id session)
                              (and then (lambda (_interrupted) (funcall then)))
                              (drover-opencode--else else)))

(defun drover-opencode--archive (session &optional then else)
  "Archive SESSION on the service; call THEN once it took, ELSE if refused.
ELSE gets the refusal's description; without it, opencode.el reports
the refusal.  The backend's :archive, which confirms (:archive-confirms):
the session's buffer closes only once the service archived it."
  (opencode-session-archive (drover-session-id session) nil
                            (and then (lambda (_info) (funcall then)))
                            (and else (lambda (error) (funcall else (opencode-error-describe error))))))

(defun drover-opencode--unarchive (session &optional then else)
  "Restore SESSION from the service's archive, then call THEN, or ELSE if refused.
ELSE gets the refusal's description; without it, opencode.el reports
the refusal.  The backend's :unarchive, which confirms
\(:unarchive-confirms)."
  (opencode-session-archive (drover-session-id session) t
                            (and then (lambda (_info) (funcall then)))
                            (and else (lambda (error) (funcall else (opencode-error-describe error))))))

(defun drover-opencode--close (session)
  "Close the buffer of SESSION without asking, as archiving does.
The session lives in the service: closing its buffer ends nothing, not
even a turn in progress, so it closes as soon as the service confirmed
the archive.  Input typed at its prompt and not sent, which opencode.el
keeps nowhere else, goes to the kill ring; the value is non-nil when
there was some.  The backend's :close."
  (when-let* ((buffer (drover-opencode--buffer session)))
    (prog1 (drover-keep-unsent
            (list (when-let* ((process (get-buffer-process buffer)))
                    (with-current-buffer buffer
                      (buffer-substring-no-properties (process-mark process) (point-max)))))
            buffer)
      (drover-kill-buffer buffer))))

(defun drover-opencode--mark-seen (session &optional then else)
  "Mark the ended turn of SESSION viewed on the service, for every client.
THEN is called once it is, at once when it was seen already, ELSE with
the refusal's description, which opencode.el otherwise tells.  The
backend's :mark-seen, which confirms (:mark-seen-confirms)."
  (opencode-session-view (drover-session-id session) nil then (drover-opencode--else else)))

(defun drover-opencode--preview (session callback)
  "Call CALLBACK with the last reply of SESSION, or nil."
  (opencode-session-last-reply (drover-session-id session) callback))

(defun drover-opencode--recap (session callback)
  "Call CALLBACK with a recap of the last turn of SESSION.
It is what `opencode-session-last-turn' fetches: the last prompt, the
reply since, the error it ended with and the files it changed, in
drover's form already.  The backend's :recap."
  (opencode-session-last-turn (drover-session-id session) callback))

(defun drover-opencode--new (directory)
  "Create a session in DIRECTORY and display it."
  (opencode-session-create :directory directory))

(defun drover-opencode--rename (session title)
  "Rename SESSION to TITLE on the service."
  (opencode-rename-session (drover-session-id session) title))

(defun drover-opencode--delete (session &optional then else)
  "Delete SESSION on the service, without asking.
THEN is called once the service deleted it, its buffer killed, ELSE
with the refusal's description, which opencode.el otherwise reports.
The backend's :delete, which confirms (:delete-confirms)."
  (opencode-session-delete (drover-session-id session) then (drover-opencode--else else)))

(defun drover-opencode--describe-field (field)
  "Return FIELD, of a form, as the backend's :requests tells it.
Its :title is its header, else its question; its :description, the
question, when the header is the title, and its :body, the Markdown
that comes before the question, bounded where it is taken in."
  (let-alist field
    (let* ((title (drover-bound-line (format "%s" (or .title .description .key ""))))
           (description (and (stringp .description)
                             (not (string-blank-p .description))
                             (string-trim (drover-bound-text .description))))
           (body (drover-bound-question-body .body)))
      (list :key (and (stringp .key) .key)
            :type (if (member .type '("string" "multiselect" "boolean" "number" "integer")) .type "string")
            :title title
            :description (and description (not (equal description title)) description)
            :body (car body)
            :body-cut (cdr body)
            :options (seq-take (seq-filter #'stringp (opencode--field-options field)) 50)
            :custom (and (or .custom (null .options)) t)))))

(defun drover-opencode--describe-requests ()
  "Return the requests the session of the current buffer waits on, as data.
As the backend's :requests tells them.  A permission's detail is the
line saying why it asks, see `opencode-permission-why'."
  (append
   (mapcar (lambda (permission)
             (list :id (plist-get permission :id) :kind 'permission
                   :title (drover-bound-line (format "%s" (or (plist-get permission :title)
                                                              (plist-get permission :action) "")))
                   :detail (drover-bound-text (and (stringp (plist-get permission :why))
                                                   (plist-get permission :why)))
                   :choices '("once" "always" "reject")))
           opencode-pending-permissions)
   (mapcar (lambda (entry)
             (let ((form (plist-get entry :form)))
               (list :id (plist-get entry :id) :kind 'question
                     :title (drover-bound-line (format "%s" (or (alist-get 'title form)
                                                                (and (opencode-form-question-p form) "Question")
                                                                "Form")))
                     :fields (mapcar #'drover-opencode--describe-field
                                     (seq-take (opencode-form-fields form) 20)))))
           (opencode-open-forms))))

(defun drover-opencode--dismiss (session then else)
  "Dismiss the requests SESSION waits on, then call THEN, or ELSE with a message.
They are its own and those of the subagents it runs in the foreground
\(see `opencode-awaited-requests'), loaded first, each dismissed as
sending a prompt past them dismisses it, the agent told why (see
`opencode-dismiss-awaited').  Nothing asks.  The backend's :dismiss."
  (drover-opencode--in-buffer
   session
   (lambda ()
     (opencode--sync-requests
      (lambda ()
        (drover-with-reporting "OpenCode dismiss"
          (opencode-dismiss-awaited (opencode-awaited-requests))
          (funcall then)))))
   else))

(defun drover-opencode--requests (session callback)
  "Call CALLBACK with what the pending requests of SESSION ask, as data.
Its buffer, opened in the background if need be, loads them first.
Nothing is shown and nothing asks.  The backend's :requests."
  (drover-opencode--in-buffer
   session
   (lambda ()
     (opencode--sync-requests
      (lambda ()
        (drover-with-reporting "OpenCode requests"
                               (funcall callback (drover-opencode--describe-requests))))))
   (lambda (message) (funcall callback (list :failure message)))))

(defun drover-opencode--field-value (field value)
  "Return VALUE, an answer received for FIELD of a form, as the service takes it.
An option's label stands for its value; text no option offers is kept
only where FIELD takes typed answers.  Nil when VALUE does not fit."
  (let-alist field
    (cl-flet ((choice (text)
                (and (stringp text)
                     (if-let* ((option (seq-find (lambda (option) (equal (alist-get 'label option) text))
                                                 .options)))
                         (or (alist-get 'value option) text)
                       (and (or .custom (null .options)) (drover-bound-text text 20 4096))))))
      (pcase .type
        ("multiselect" (and (vectorp value)
                            (let ((chosen (mapcar #'choice (seq-take value 50))))
                              (and (not (memq nil chosen)) (vconcat chosen)))))
        ("boolean" (cond ((eq value t) t) ((eq value :false) :false)))
        ((or "number" "integer") (and (numberp value) value))
        (_ (choice value))))))

(defun drover-opencode--answer (session id answer then else)
  "Answer the request ID of SESSION with ANSWER, then call THEN, or ELSE.
ANSWER is (:decision CHOICE) for a permission, (:answer PAIRS) for a
form, PAIRS a list of (KEY . VALUE) by the keys of its fields, as
strings, or (:dismiss t).  Nothing asks the user.  The backend's
:answer."
  (drover-opencode--in-buffer
   session
   (lambda ()
     (opencode--sync-requests
      (lambda ()
        (drover-with-reporting "OpenCode answer"
          (let ((permission (seq-find (lambda (p) (equal (plist-get p :id) id)) opencode-pending-permissions))
                (entry (opencode--form-find :id id)))
            (cond
             (permission
              (let ((decision (plist-get answer :decision)))
                (if (not (member decision '("once" "always" "reject")))
                    (funcall else "no such choice")
                  (let ((drover-opencode--answering t))
                    (opencode-permission-reply permission (intern decision)))
                  (funcall then))))
             ((not (and entry (not (plist-get entry :submitted))))
              (funcall else "no such request pending"))
             ((plist-get answer :dismiss)
              (opencode-form-send entry t)
              (funcall then))
             (t
              (let* ((pairs (plist-get answer :answer))
                     (form (plist-get entry :form))
                     (body nil))
                (dolist (field (opencode-form-fields form))
                  (let* ((key (alist-get 'key field))
                         (given (and (stringp key) (assoc key pairs)))
                         (value (and given (drover-opencode--field-value field (cdr given)))))
                    (when value
                      (push (cons (intern key) value) body))))
                (plist-put entry :submitted t)
                (opencode-request
                 'post (format "/api/session/%s/form/%s/reply" opencode-session-id id)
                 :body `((answer . ,(or (nreverse body) (opencode-empty-object))))
                 :then (lambda (_)
                         (drover-with-reporting "OpenCode answer"
                           (opencode--form-resolved id)
                           (funcall then)))
                 :else (lambda (error)
                         (drover-with-reporting "OpenCode answer"
                           (plist-put entry :submitted nil)
                           (funcall else (opencode-error-describe error)))))))))))))
   else))

(defun drover-opencode--pending-prompts (session)
  "Return how many pending prompts of SESSION can be withdrawn, maybe 0.
Its buffer keeps them: a session without one has none to withdraw.
The backend's :pending-prompts."
  (opencode-pending-prompts (drover-session-id session)))

(defun drover-opencode--edit-pending (session)
  "Withdraw a pending prompt of SESSION, read when several, to edit it.
The service cancels it; its text, with its attachments, goes to
`opencode-withdrawn-prompt-function', drover's prompt set to go to
SESSION unless the user chose otherwise (see
`drover-opencode-edit-withdrawn').  Its buffer need not be shown.
The backend's :edit-pending."
  (opencode-edit-pending-prompt nil (drover-session-id session)))

;; A prompt opencode.el withdraws comes back later, once the service
;; cancelled it, through `opencode-withdrawn-prompt-function', for its
;; buffer and text alone: those withdrawn for another host are told
;; apart by their session, collected while its withdrawal runs.

(defvar drover-opencode--withdrawals (make-hash-table :test #'equal)
  "The texts withdrawn for another host so far, newest first, by session.
Its OpenCode identifier is the key.  A session is listed while
`drover-opencode--withdraw-pending' withdraws its prompts, which
`drover-opencode-edit-withdrawn' then keeps there.")

(defconst drover-opencode--withdraw-poll 0.1
  "Seconds between looks at the prompts being withdrawn for another host.")

(defun drover-opencode--withdrawing-p (buffer ids)
  "Return non-nil while a prompt of IDS is still being withdrawn in BUFFER.
One left the inbox, cancelled or delivered, or whose withdrawal was
refused, is settled; all are once BUFFER is gone."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (seq-some (lambda (id)
                     (when-let* ((entry (opencode-inbox-entry id)))
                       (plist-get (cdr entry) :withdraw)))
                   ids))))

(defun drover-opencode--withdraw-pending (session then else)
  "Withdraw every pending prompt of SESSION, and give THEN their texts.
As `drover-opencode--edit-pending' withdraws one, through opencode.el,
but each, nothing read nor shown: once the service cancelled them,
their texts, attachments on their labels, go to THEN, oldest first,
rather than to drover's prompt.  A prompt delivered meanwhile is not
withdrawn.  The withdrawal is waited for `drover-opencode-timeout'
seconds at most, asynchronously; ELSE gets a message when none came
back by then.  The backend's :withdraw-pending."
  (let* ((id (drover-session-id session))
         (buffer (drover-opencode--buffer session))
         (ids (and buffer (with-current-buffer buffer
                            (mapcar #'car (seq-remove (lambda (entry) (plist-get (cdr entry) :withdraw))
                                                      (opencode-inbox--shown))))))
         (deadline (+ (float-time) drover-opencode-timeout)))
    (cond
     ((null ids) (funcall then nil))
     ((gethash id drover-opencode--withdrawals)
      (funcall else "its pending prompts are being withdrawn already"))
     (t
      (puthash id (list nil) drover-opencode--withdrawals)
      (dolist (prompt ids)
        (condition-case nil
            (opencode-edit-pending-prompt prompt id)
          ;; Delivered meanwhile.
          (user-error nil)))
      (let ((timer nil))
        (setq timer
              (run-at-time
               0 drover-opencode--withdraw-poll
               (lambda ()
                 (drover-with-reporting "OpenCode withdrawal"
                   (let ((late (> (float-time) deadline)))
                     (when (or late (not (drover-opencode--withdrawing-p buffer ids)))
                       (cancel-timer timer)
                       (let ((texts (reverse (car (gethash id drover-opencode--withdrawals)))))
                         (remhash id drover-opencode--withdrawals)
                         (if (and late (null texts))
                             (funcall else "the service did not withdraw its pending prompts in time")
                           (funcall then texts))))))))))))))

(defun drover-opencode--supports (_session operation)
  "Return non-nil when OPERATION applies to the session.
Prompts are withdrawn for another host only while those opencode.el
withdraws come to drover (see `drover-opencode-edit-withdrawn').  The
backend's :supports."
  (or (not (eq operation :withdraw-pending))
      (and (eq (bound-and-true-p opencode-withdrawn-prompt-function) #'drover-opencode-edit-withdrawn)
           (fboundp 'opencode-inbox--shown)
           t)))

(defvar drover-opencode--first-prompts (make-hash-table :test #'equal)
  "The first prompt of each OpenCode session read, by its identifier.")

(defvar drover-opencode--first-prompts-read nil
  "When OpenCode's first prompts were read until, in milliseconds, or nil.")

(defun drover-opencode-read-first-prompts (days)
  "Read the first prompts of OpenCode's sessions from its database, since last.
The first prompt of each session written since the last read, back DAYS
days the first time, read only, cut to 2000 characters.  Return non-nil
when one was new.  Its sessions' :first-prompt tells them (see
`drover-session-first-prompt')."
  (drover-with-reporting "first prompts of OpenCode"
    (when-let* (((fboundp 'sqlite-available-p))
                ((sqlite-available-p))
                ((stringp drover-opencode-database))
                ((file-readable-p drover-opencode-database)))
      (let ((db (sqlite-open drover-opencode-database t))
            (found nil))
        (unwind-protect
            (let* ((since (or drover-opencode--first-prompts-read
                              (* 1000 (floor (- (float-time) (* 86400 days))))))
                   (rows (sqlite-select
                          db
                          "SELECT m.session_id, json_extract(m.data, '$.text'), m.time_created FROM session_message m WHERE m.type = 'user' AND m.time_created > ?1 AND m.seq = (SELECT min(seq) FROM session_message WHERE session_id = m.session_id AND type = 'user') ORDER BY m.time_created LIMIT 5000"
                          (list since))))
              (pcase-dolist (`(,session ,text ,time) rows)
                (when (numberp time)
                  (setq since (max since time)))
                (when (and (stringp session) (stringp text))
                  (let ((text (string-limit text 2000)))
                    (unless (equal (gethash session drover-opencode--first-prompts) text)
                      (puthash session text drover-opencode--first-prompts)
                      (setq found t)))))
              (setq drover-opencode--first-prompts-read since))
          (sqlite-close db))
        found))))

(defun drover-opencode--first-prompt (session)
  "Return the first prompt of SESSION's OpenCode session, as last read, or nil.
See `drover-opencode-read-first-prompts'.  The backend's :first-prompt."
  (and (eq (drover-session-engine session) 'opencode)
       (gethash (drover-session-engine-id session) drover-opencode--first-prompts)))

(defconst drover-opencode--first-reply-limit 4000
  "Characters at most of the reply to a first prompt read from the database.")

(defun drover-opencode-first-reply (id)
  "Return the agent's reply to the first prompt of OpenCode's session ID.
As `drover-session-first-reply' tells it: the text of the last
assistant message with text before the session's second prompt, read
only from its database, `drover-opencode-database'; `none' when it has
none; nil while the session has a single prompt, or when the database
cannot be read.  Its text is in its parts, or, as an older service
kept it, in the message itself."
  (when-let* (((stringp id))
              ((fboundp 'sqlite-available-p))
              ((sqlite-available-p))
              ((stringp drover-opencode-database))
              ((file-readable-p drover-opencode-database)))
    (let ((db (sqlite-open drover-opencode-database t)))
      (unwind-protect
          (when-let* ((second (caar (sqlite-select
                                     db "SELECT seq FROM session_message WHERE session_id = ?1 AND type = 'user' ORDER BY seq LIMIT 1 OFFSET 1"
                                     (list id)))))
            (let* ((parts (sqlite-select db "SELECT 1 FROM sqlite_master WHERE type = 'table' AND name = 'session_part'"))
                   (rows (sqlite-select
                          db
                          (concat "WITH texts(seq, ordinal, text) AS ("
                                  (and parts
                                       "SELECT m.seq, p.ordinal, json_extract(p.data, '$.text') FROM session_message m JOIN session_part p ON p.message_id = m.id WHERE m.session_id = ?1 AND m.type = 'assistant' AND m.seq < ?2 AND p.type = 'text' UNION ALL ")
                                  "SELECT m.seq, CAST(c.key AS INTEGER), json_extract(c.value, '$.text') FROM session_message m, json_each(m.data, '$.content') c WHERE m.session_id = ?1 AND m.type = 'assistant' AND m.seq < ?2 AND json_extract(c.value, '$.type') = 'text'), "
                                  "kept AS (SELECT * FROM texts WHERE text IS NOT NULL AND trim(text) <> '') "
                                  "SELECT text FROM kept WHERE seq = (SELECT max(seq) FROM kept) ORDER BY ordinal")
                          (list id second)))
                   (text (string-trim (mapconcat (lambda (row) (if (stringp (car row)) (car row) "")) rows "\n"))))
              (if (string-empty-p text)
                  'none
                (string-limit text drover-opencode--first-reply-limit))))
        (sqlite-close db)))))

(defun drover-opencode--first-reply (session)
  "Return the agent's reply to the first prompt of SESSION's OpenCode session.
See `drover-opencode-first-reply'.  The backend's :first-reply."
  (and (eq (drover-session-engine session) 'opencode)
       (drover-opencode-first-reply (drover-session-engine-id session))))

(defun drover-opencode--fork (session)
  "Fork SESSION whole into a new session, and display it."
  (opencode-session-fork (drover-session-id session)))

(defun drover-opencode--compact (session)
  "Compact the conversation of SESSION."
  (opencode-session-compact (drover-session-id session)))

(defun drover-opencode--fork-hidden (session then else)
  "Fork SESSION whole into a new session, its buffer made but not displayed.
The service copies the conversation, as for `opencode-session-fork',
which shows the copy.  THEN receives the fork's `drover-session' once
its buffer exists, ELSE a message; the fork is waited for at most
`drover-opencode-timeout' seconds, asynchronously.  The backend's
:fork-hidden."
  (let* ((id (drover-session-id session))
         (timer nil)
         (settle (drover-opencode--once
                  (lambda (function value)
                    (when timer (cancel-timer timer))
                    ;; Called back from a timer or a process.
                    (drover-with-reporting "OpenCode fork"
                      (funcall function value))))))
    (cl-flet ((fail (message) (funcall settle else message)))
      (condition-case err
          (progn
            (setq timer (run-at-time drover-opencode-timeout nil
                                     #'fail "Timed out waiting for the fork of the OpenCode session"))
            (opencode-request
             'post (format "/api/session/%s/fork" id)
             :directory (or (plist-get (opencode-state-get id) :directory) (drover-session-directory session))
             :buffer nil
             :body (opencode-empty-object)
             :then (lambda (response)
                     (opencode-session-open
                      (opencode-request-data response)
                      :no-display t
                      :callback (lambda (info)
                                  (funcall settle then
                                           (drover-opencode--session-of
                                            opencode-session-id (alist-get 'title info) default-directory)))
                      :else (lambda (error) (fail (opencode-error-describe error)))))
             :else (lambda (error) (fail (opencode-error-describe error)))))
        (error (fail (drover-error-message err)))))))

;;;; Prompt operations

(defun drover-opencode--once (function)
  "Return a function calling FUNCTION with its arguments, the first time only.
An error FUNCTION signals is reported with `drover-warn': such callbacks
may run from a process filter or a timer, where no error may escape."
  (let ((called nil))
    (lambda (&rest arguments)
      (unless called
        (setq called t)
        (condition-case err
            (apply function arguments)
          (error (drover-warn "OpenCode: %s" (drover-error-message err))))))))

(defun drover-opencode--in-buffer (session function else)
  "Call FUNCTION with no argument in the buffer of SESSION.
A session without a buffer is opened first, without displaying it,
FUNCTION then running once its transcript is loaded.  ELSE receives a
message when the session cannot be opened, or when FUNCTION signals."
  (condition-case err
      (if-let* ((buffer (drover-opencode--buffer session)))
          (with-current-buffer buffer
            (funcall function))
        (opencode-session-open-by-id
         (drover-session-id session)
         :no-display t
         :callback (lambda (_info)
                     (condition-case err
                         (funcall function)
                       (error (funcall else (drover-error-message err)))))
         :else (lambda (error) (funcall else (opencode-error-describe error)))))
    (error (funcall else (drover-error-message err)))))

(defun drover-opencode--switch-failure (buffer label next)
  "Return a switch's failure handler passing LABEL of BUFFER to NEXT.
The handler takes an `opencode-error', or opencode.el's message for an
agent the session cannot run.  The failure passed says, by its text
property `drover-failure', `lost', that the service did not answer
rather than refused, as a scheduled prompt applying the options reads
it (see `drover-schedule--switch-outcome')."
  (lambda (error)
    (drover-with-reporting "OpenCode options"
      (let ((lost (and (opencode-error-p error)
                       (let ((status (opencode-error-status error)))
                         (not (and (integerp status) (<= 400 status 499)))))))
        (funcall next (propertize (format (if lost "%s did not take %s (%s)" "%s refused %s (%s)")
                                          (buffer-name buffer) label (opencode-error-describe error))
                                  'drover-failure (and lost 'lost)))))))

(defun drover-opencode--variant-ref (variant)
  "Return the model reference this session buffer runs, naming VARIANT, or nil."
  (and opencode-session-model
       (drover-opencode--ref-with-variant opencode-session-model variant)))

(defun drover-opencode--option-steps (buffer agent model variant)
  "Return the steps applying explicit options to the session of BUFFER.
They are steps of `drover-run-steps'.  AGENT switches through
`opencode-switch-agent', which selects the model the agent pins, or
MODEL with VARIANT when MODEL is chosen; without AGENT, MODEL is
selected alone.  MODEL chosen without VARIANT runs the variant the
service saved for it (see `drover-opencode--chosen-variant').  A VARIANT
alone applies to the model the session runs once the agent switched.
Each step settles before the next, since the service applies every
switch to the turns that follow."
  (let ((explicit (and model
                       (drover-opencode-model-ref
                        model (drover-opencode--chosen-variant
                               model variant (buffer-local-value 'default-directory buffer))))))
    (cl-flet ((in-buffer (function)
                (lambda (next)
                  (if (buffer-live-p buffer)
                      (with-current-buffer buffer (funcall function next))
                    (funcall next "The session buffer is gone")))))
      (delq nil
            (list
             (when agent
               (let ((label (format "agent %s" agent)))
                 (cons label
                       (in-buffer
                        (lambda (next)
                          (opencode-switch-agent
                           agent :model explicit :then next
                           :else (drover-opencode--switch-failure buffer label next)))))))
             (when (or (and explicit (not agent)) (and variant (not explicit)))
               (let ((label (if explicit
                                (format "model %s" (drover-model-label model))
                              (format "variant %s" variant))))
                 (cons label
                       (in-buffer
                        (lambda (next)
                          (if-let* ((ref (or explicit (drover-opencode--variant-ref variant))))
                              (opencode-switch-model
                               ref :then next
                               :else (drover-opencode--switch-failure buffer label next))
                            (funcall next (format "%s names no model to run variant %s on"
                                                  (buffer-name buffer) variant)))))))))))))

(defun drover-opencode--switch-target (buffer agent model variant)
  "Return what the session of BUFFER runs once AGENT, MODEL and VARIANT applied.
The value is a plist of :agent and :model, a model reference, for
`opencode-check-send', naming only what the steps of
`drover-opencode--option-steps' change; an agent the session cannot
run, which the switch refuses, is left out.  The agent catalog is
waited for, as its pins decide the model."
  (with-current-buffer buffer
    (let* ((info (and agent
                      (drover-opencode--catalog-wait 'agent default-directory)
                      (seq-find (lambda (entry) (equal (alist-get 'id entry) agent))
                                (opencode-primary-agents))))
           (ref (cond
                 (model (drover-opencode-model-ref
                         model (drover-opencode--chosen-variant model variant default-directory t)))
                 (variant (drover-opencode--ref-with-variant
                           (or (alist-get 'model info) opencode-session-model) variant))
                 (t (alist-get 'model info)))))
      `(,@(when (and info (not (equal agent opencode-session-agent))) (list :agent agent))
        ,@(when (and ref (not (opencode-same-model-p ref opencode-session-model)))
            (list :model ref))))))

(defun drover-opencode--check (session text options)
  "Run the send checks of SESSION on TEXT, as for input typed in its buffer.
A TEXT that begins with a command its service is known to offer is
checked as that command, which it is sent as (see
`drover-opencode--command').
OPTIONS are the explicit options about to be applied, so the checks
consider the turn they lead to (see `drover-opencode--switch-target').
Return `cancel' or `discard' as `opencode-check-send' returns them, or
a token (:metadata METADATA :waits WAITS): the metadata to send with,
and whether the prompt is to wait on a request the session awaits (see
`opencode-send-waits').  The checks may ask, such as the prompt cache
guard before an idle session sends its context uncached, or what to do
while the session waits on a request, so they run from the command.
They read the session's buffer: a session without one is checked by
nothing.  The backend's :check."
  (when-let* ((buffer (drover-opencode--buffer session)))
    (with-current-buffer buffer
      (let* ((opencode-send-waits nil)
             (command (drover-prompt-command text))
             (decision (opencode-check-send
                        (append (if (and command
                                         ;; As far as its commands are known now: nothing is waited for.
                                         (seq-find (lambda (known) (equal (alist-get 'name known) (car command)))
                                                   (opencode-catalog 'command)))
                                    (list :kind 'command :text text :name (car command) :arguments (cdr command))
                                  (list :kind 'prompt :text text))
                                (drover-opencode--switch-target buffer (plist-get options :agent)
                                                                (plist-get options :model)
                                                                (plist-get options :variant))))))
        (if (memq decision '(cancel discard))
            decision
          (list :metadata decision :waits opencode-send-waits))))))

(defun drover-opencode--waits (_session token)
  "Return non-nil when the prompt sent with TOKEN waits on a request.
TOKEN is what `drover-opencode--check' returned.  The backend's :waits."
  (plist-get token :waits))

(defun drover-opencode--apply-options (session options then &optional else)
  "Apply the explicit OPTIONS to the running SESSION, then call THEN.
OPTIONS are already filtered for SESSION.  Each option is a request to
the service, chained by `drover-opencode--option-steps': the agent
first, keeping the current model and variant unless it pins its own or
OPTIONS name one, then a lone variant on the model the session runs.
THEN runs once they succeed; ELSE receives a failure string when a
step fails.  Without ELSE, failures are reported and skipped.
The backend's :apply-options."
  (let ((agent (plist-get options :agent))
        (model (plist-get options :model))
        (variant (plist-get options :variant))
        (then (drover-opencode--once then)))
    (if (not (or agent model variant))
        (funcall then)
      (drover-opencode--in-buffer
       session
       (lambda ()
         (drover-run-steps (drover-opencode--option-steps (current-buffer) agent model variant)
                           then else))
       (lambda (message)
         (if else (funcall else message)
           (drover-warn "Could not open %s: %s" (drover-session-display-title session) message)
           (funcall then)))))))

(defun drover-opencode--restore-refused-p (error)
  "Return non-nil when ERROR, of a send, is the refusal to restore its session.
opencode.el restores an archived session before sending to it, through
a PATCH of the session, whose error the send's ELSE then gets."
  (and (opencode-error-p error) (eq (opencode-error-method error) 'patch)))

(defun drover-opencode--restore-failure (session error)
  "Return, on one line, that SESSION could not leave the archive, as ERROR tells."
  (format "Could not restore %s from the archive: %s"
          (drover-bound-line (drover-session-display-title session))
          (opencode-error-describe error)))

(defun drover-opencode--send-failure (session name error)
  "Return, on one line, why sending to SESSION failed with ERROR.
ERROR is an `opencode-error'.  A refused restore from the archive says
SESSION could not be restored, nothing sent; another, that NAME, the
session's buffer or title, did not take the prompt."
  (if (drover-opencode--restore-refused-p error)
      (drover-opencode--restore-failure session error)
    (format "%s did not take the prompt: %s" name (opencode-error-describe error))))

(defun drover-opencode--send (session text token &optional attachments)
  "Send TEXT as a prompt of SESSION, with the metadata TOKEN holds.
TOKEN is what `drover-opencode--check' returned.  ATTACHMENTS, the
prompt's, as opencode.el's labels carry them, go with it (see
`drover-opencode-edit-old-input').  The prompt goes straight to the
service, past any input half typed in the buffer; the transcript shows
it once the service delivered it.  The service queues or steers a
prompt sent while a turn runs, so the session needs not be idle.  An
archived session is restored first, by opencode.el, a refusal told as
such.  The backend's :send."
  (drover-opencode--in-buffer
   session
   (lambda ()
     (let ((buffer (current-buffer)))
       (opencode-session-send
        text :show t :metadata (plist-get token :metadata) :attachments attachments
        :else (lambda (error)
                (drover-with-reporting "OpenCode prompt"
                  (drover-warn "%s; it is in the kill ring"
                               (drover-opencode--send-failure session (buffer-name buffer) error)))))))
   (lambda (message)
     (drover-warn "%s did not take the prompt: %s; it is in the kill ring"
                  (drover-session-display-title session) message))))

(defun drover-opencode--commands (session callback)
  "Call CALLBACK with the names of the slash commands SESSION offers.
Those of its service for its directory, as its buffer completes them:
asked of the service when not known yet, without waiting.  With nil
when its buffer cannot be opened or the service does not tell them:
the prompt then goes as text.  The backend's :commands."
  (let ((answered nil))
    (cl-flet ((answer (names)
                (unless answered
                  (setq answered t)
                  (funcall callback names))))
      (drover-opencode--in-buffer
       session
       (lambda ()
         (opencode-catalog-fetch
          'command
          (lambda (commands)
            (answer (seq-keep (lambda (command)
                                (let ((name (alist-get 'name command)))
                                  (and (stringp name) name)))
                              commands)))
          nil
          (lambda (_error) (answer nil))))
       (lambda (_message) (answer nil))))))

(defconst drover-opencode-submitted-metadata '((drover . ((submitted . t))))
  "Metadata of the prompts `drover-opencode--submit' sends.
They come from an agent, a schedule or another host, never from the
user typing in this session, which code deciding on the user's behalf,
such as a plugin approving what the user's last prompt asked, can tell
from the stored message: {\"drover\": {\"submitted\": true}}.  A prompt
of drover's queue adds its run (see `drover-opencode--submitted').")

(defun drover-opencode--submitted (text)
  "Return the metadata of the prompt TEXT drover submits.
`drover-opencode-submitted-metadata', with the identifier of the run of
the scheduled prompt TEXT is, its text property `drover-run', as `run'
beside `submitted': by it the prompt is found again once recorded (see
`drover-opencode--received')."
  (let ((run (and (stringp text) (not (string-empty-p text)) (get-text-property 0 'drover-run text)))
        (metadata (copy-tree drover-opencode-submitted-metadata)))
    (when run
      (setf (alist-get 'run (alist-get 'drover metadata)) (substring-no-properties run)))
    metadata))

(defun drover-opencode--not-sent (error)
  "Return what ERROR, of a prompt's request, tells of the prompt, in a list.
As the ELSE of a backend's :submit takes it: `refused' when the service
answered that it does not take it; t when it did not go, for a cause
that may pass, such as a session at work or a directory not mounted;
nothing when it may have gone.  Told by ERROR's status, tag and method
alone.  opencode.el tells no connection that never opened from one lost
once the prompt was on its way: neither has a status, and the prompt is
then looked for (see `drover-opencode--received')."
  (when (opencode-error-p error)
    (let ((status (opencode-error-status error)))
      (cond ((or (memql status '(401 408 425 429))
                 (member (opencode-error-tag error) '("SessionBusyError" "LocationNotFoundError")))
             (list t))
            ((and (integerp status) (<= 400 status 499)) (list 'refused))
            ((drover-opencode--restore-refused-p error) (list t))))))

(defun drover-opencode--command (session name arguments options)
  "Run the slash command NAME of SESSION with ARGUMENTS, as its buffer runs one.
Through opencode.el's `opencode-session-command': the service expands
the command, and the transcript shows it once, as the command, what it
expanded to folded under it.  It goes straight to the service, past any
draft, and is queued or steered while a turn runs, as a prompt is.
OPTIONS is as the backend's :command gets it.  Sent, with a :token, it
carries the token's metadata, and a failure is told as a prompt's; the
service takes no attachment with a command, so those of :attachments
are left out, which is told.  Submitted, with :then and :else, it
carries `drover-opencode-submitted-metadata', and one of them is called
once.  The backend's :command."
  (let* ((then (plist-get options :then))
         (else (plist-get options :else))
         (submitted (or then else))
         (attachments (plist-get options :attachments))
         (title (drover-session-display-title session))
         (settled nil))
    (cl-flet ((settle (function &rest arguments)
                (unless settled
                  (setq settled t)
                  (drover-with-reporting "OpenCode command"
                    (apply function arguments)))))
      (when attachments
        (drover-warn "%d attachment%s did not go to %s: /%s is a command, which takes none"
                     (length attachments) (if (cdr attachments) "s" "") title name))
      (drover-opencode--in-buffer
       session
       (lambda ()
         (let ((buffer (current-buffer)))
           (opencode-session-command
            name arguments
            :metadata (if submitted
                          (drover-opencode--submitted name)
                        (plist-get (plist-get options :token) :metadata))
            :accept-thinking-loss (and submitted drover-opencode-accept-thinking-loss)
            :then (lambda (_)
                    (when then (settle then)))
            :else (lambda (error)
                    (cond
                     ((not submitted)
                      (settle #'drover-warn "%s; it is in the kill ring"
                              (drover-opencode--send-failure session (buffer-name buffer) error)))
                     ((not else))
                     ((drover-opencode--restore-refused-p error)
                      (apply #'settle else (drover-opencode--restore-failure session error)
                             (drover-opencode--not-sent error)))
                     (t (apply #'settle else (opencode-error-describe error)
                               (drover-opencode--not-sent error))))))))
       (lambda (message)
         (if (and submitted else)
             (settle else message t)
           (settle #'drover-warn "%s did not take the prompt: %s; it is in the kill ring" title message)))))))

(defun drover-opencode--blocker (session)
  "Say why the buffer of SESSION cannot take a prompt now, or nil once it can.
The service queues or steers a prompt past a draft and a running turn,
so the buffer needs only be loaded and connected.  The backend's
:blocker."
  (if-let* ((buffer (drover-opencode--buffer session)))
      (with-current-buffer buffer
        (unless (opencode-session-ready-p)
          "the session is not loaded or not connected to OpenCode"))
    "the session has no buffer"))

(defun drover-opencode--submit (session text then else &optional attachments)
  "Send TEXT as a prompt of SESSION now, then call THEN, or ELSE with a message.
TEXT goes as text, past any draft, and shows once delivered, with
`drover-opencode-submitted-metadata', ATTACHMENTS with it, as
`drover-opencode--attach-file' makes them; one that begins with a
command of SESSION is run as the command before it comes here (see
`drover-opencode--command').
Stale-thinking consent follows `drover-opencode-accept-thinking-loss'.
A session without a buffer, as one archiving closed, is opened first,
not shown, as `drover-opencode--send' opens it; an archived session is
restored by opencode.el first.  When nothing was sent, the session not
opened or not restored, or the service refusing TEXT, ELSE gets a second
argument (see `drover-opencode--not-sent').  The backend's :submit."
  (let ((settled nil))
    (cl-flet ((settle (function &rest arguments)
                (unless settled
                  (setq settled t)
                  (drover-with-reporting "OpenCode prompt"
                    (apply function arguments)))))
      (drover-opencode--in-buffer
       session
       (lambda ()
         (opencode-session-send
          text :show t :accept-thinking-loss drover-opencode-accept-thinking-loss
          :metadata (drover-opencode--submitted text) :attachments attachments
          :then (lambda (_item) (settle then))
          :else (lambda (error)
                  (apply #'settle else
                         (if (drover-opencode--restore-refused-p error)
                             (drover-opencode--restore-failure session error)
                           (opencode-error-describe error))
                         (drover-opencode--not-sent error)))))
       (lambda (message) (settle else message t))))))

(defconst drover-opencode--received-page 100
  "Prompts of a session read in one request, looking for one it got.")

(defun drover-opencode--received (query callback)
  "Tell CALLBACK whether a session got the prompt QUERY tells.
The service is asked for the prompts the session has not taken yet,
its inbox, then for those it took since QUERY's :since, the newest
first: one taken meanwhile leaves the first for the second.  A prompt
this backend submitted carries QUERY's :run in its metadata, which
alone tells it, a command's text being what the command expands to; one
of another front end, or without a run, is told by its text (see
`drover-prompts-match').  The engine's :received (see
`drover-register-engine')."
  (let* ((path (format "/api/session/%s/" (url-hexify-string (plist-get query :id))))
         (directory (plist-get query :directory))
         (since (plist-get query :since))
         (run (and (eq (plist-get query :backend) 'opencode) (plist-get query :run)))
         (alike nil)
         (answered nil))
    (unless run
      (require 'drover-prompts))
    (cl-labels
        ((answer (&rest found)
           (unless answered
             (setq answered t)
             (apply callback found)))
         (ask (what parameters then)
           (opencode-request
            'get (concat path what) :directory directory :buffer nil :query parameters
            :then (lambda (response)
                    (condition-case err
                        (funcall then response)
                      (error (answer nil (drover-error-message err)))))
            :else (lambda (error)
                    (if (equal (opencode-error-tag error) "SessionNotFoundError")
                        (answer 'gone)
                      (answer nil (opencode-error-describe error))))))
         (this-p (text metadata)
           (if run
               (equal run (alist-get 'run (alist-get 'drover metadata)))
             (pcase (and (stringp text) (drover-prompts-match (plist-get query :text) text))
               ('same t)
               ('alike (setq alike t) nil))))
         (time (record)
           (opencode-time-seconds (alist-get 'created (alist-get 'time record))))
         (waiting (response)
           (let ((item (seq-find (lambda (item)
                                   (let ((payload (alist-get 'payload item)))
                                     (and (equal (alist-get 'type item) "user")
                                          (this-p (alist-get 'text payload) (alist-get 'metadata payload)))))
                                 (opencode-request-data response))))
             (if item
                 (answer 'received (time item))
               (page nil))))
         (page (cursor)
           (ask "message"
                `((type . "user") (limit . ,drover-opencode--received-page)
                  ,(if cursor (cons 'cursor cursor) '(order . "desc")))
                (lambda (response)
                  (let* ((messages (seq-filter (lambda (message) (equal (alist-get 'type message) "user"))
                                               (opencode-request-data response)))
                         (recent (seq-take-while (lambda (message)
                                                   (>= (or (time message) since) since))
                                                 messages))
                         (found (seq-find (lambda (message)
                                            (this-p (alist-get 'text message) (alist-get 'metadata message)))
                                          recent))
                         (next (alist-get 'next (alist-get 'cursor response))))
                    (cond
                     (found (answer 'received (time found)))
                     ((and next (length= recent (length messages))) (page next))
                     (alike (answer 'untold "its session got a prompt that begins as it does, but differs"))
                     (t (answer 'absent))))))))
      (ask "inbox" nil #'waiting))))

;;;; Files attached

(defun drover-opencode--attach-file (_session file name)
  "Return FILE, of this host, attached as NAME, as opencode.el's labels carry it.
The service this backend follows is this host's, which reads it.  The
backend's :attach-file."
  (list :file `((uri . ,(opencode--file-uri file)) (name . ,name))))

(defun drover-opencode--attachment-file (data)
  "Return the file of this host DATA, an attachment of opencode.el's, attaches.
As (:name NAME :file FILE) for a file URI naming a regular file here,
\(:name NAME :data BYTES) for a data URI, which holds its contents; nil
for any other, a subagent, a skill or a file of another host's
service.  The backend's :attachment-file."
  (when-let* ((file (plist-get data :file))
              ((listp file))
              (uri (alist-get 'uri file))
              ((stringp uri)))
    (let ((name (and (stringp (alist-get 'name file)) (alist-get 'name file))))
      (if (string-match "\\`data:[^,]*;base64,\\(.*\\)\\'" uri)
          (when-let* ((bytes (ignore-errors (base64-decode-string (match-string 1 uri)))))
            (list :name (or name "attachment") :data bytes))
        (when-let* ((path (opencode--uri-file uri))
                    ((file-regular-p path)))
          (list :name (or name (file-name-nondirectory path)) :file path))))))

(defvar drover-opencode--notices-posting (make-hash-table :test #'equal)
  "The identifiers of the notices being posted to the service.")

(defun drover-opencode--notice (session notices)
  "Give the agent of SESSION each of NOTICES through the service.
A notice is posted as a synthetic message that resumes nothing (POST
/api/session/ID/synthetic, `resume' false, delivery `steer'): it starts
no turn, changes neither the status nor the prompts pending, and reaches
the agent in the running turn's next step, or with the next prompt
steered in.  One posted is delivered; one the service refused is held
no longer, and posted again with the next notice or prompt.  The
identifiers of those being posted are returned.  The backend's :notice."
  (let ((id (drover-session-id session))
        (key (drover--conversation-key session))
        (title (drover-bound-line (format "%s" (drover-session-display-title session)) 80)))
    (dolist (notice notices)
      (let ((notice-id (plist-get notice :id)))
        (unless (gethash notice-id drover-opencode--notices-posting)
          (puthash notice-id t drover-opencode--notices-posting)
          (condition-case err
              (opencode-request
               'post (format "/api/session/%s/synthetic" id)
               :directory (or (plist-get (opencode-state-get id) :directory) (drover-session-directory session))
               :buffer nil
               ;; No metadata: opencode.el reads a source or a job there as a job's end.
               :body `((text . ,(drover-notice-text notice))
                       (description . "Notice from drover")
                       (delivery . "steer")
                       (resume . :false))
               :then (lambda (_response)
                       (drover-with-reporting "OpenCode notice"
                         (remhash notice-id drover-opencode--notices-posting)
                         (drover-notices-delivered key (list notice-id))))
               :else (lambda (error)
                       (drover-with-reporting "OpenCode notice"
                         (remhash notice-id drover-opencode--notices-posting)
                         (drover-notices-release key (list notice-id))
                         (drover-warn "%s was not told a notice, which goes again with its next prompt: %s"
                                      title (opencode-error-describe error)))))
            (error (remhash notice-id drover-opencode--notices-posting)
                   (drover-warn "%s was not told a notice, which goes again with its next prompt: %s"
                                title (drover-error-message err)))))))
    (seq-keep (lambda (notice)
                (and (gethash (plist-get notice :id) drover-opencode--notices-posting)
                     (plist-get notice :id)))
              notices)))

(defun drover-opencode--ready ()
  "Return non-nil once the registry lists the sessions the service runs.
The backend's :ready."
  (opencode-state-ready-p))

;;;; Scheduling the input

(defun drover-opencode-schedule-input ()
  "Schedule the input of this session buffer for a later turn of its session.
Ask when (see `drover-schedule-read-when'), the end of the running turn
first while one runs: that queues the input after the turn through
opencode.el, which shows it in the buffer, where it can still be edited
or withdrawn, outside drover's queue.  At another time, the input is
the prompt, cleared once scheduled; with nothing typed, the prompt is
read.  Input attaching files cannot be scheduled.  The prompt action
`schedule' of OpenCode session buffers.  In the buffer of another
host's session, relayed here, that host's queue keeps the prompt, the
events offered being its own (see `drover-schedule-buffer-target')."
  (interactive)
  (require 'drover-schedule)
  (drover-schedule-load)
  (let* ((target (drover-schedule-buffer-target))
         (input (and (get-buffer-process (current-buffer))
                     (buffer-substring-no-properties (opencode-pmark) (point-max))))
         (typed (and input (not (string-blank-p input)))))
    (drover-schedule-with-events-of
     target
     (lambda ()
       (let ((chosen (drover-schedule-read-when (eq opencode-session-status 'busy))))
         (cond
          ((eq (car chosen) 'turn-end)
           (unless typed
             (let ((text (drover-schedule-read-prompt)))
               (delete-region (opencode-pmark) (point-max))
               (goto-char (point-max))
               (insert text)))
           (goto-char (point-max))
           (opencode-queue-input))
          ((and typed opencode--attachments)
           (user-error "The input attaches files, which a scheduled prompt cannot carry"))
          (t
           (drover-schedule-enqueue target chosen
                                    (if typed (string-trim input) (drover-schedule-read-prompt)))
           (when typed
             (delete-region (opencode-pmark) (point-max))))))))))

(defun drover-opencode--new-session-model (defaults agent model variant &optional directory)
  "Return the model reference a new session in DIRECTORY starts on, or nil.
Nil lets `opencode-session-create' choose: the model AGENT pins, AGENT
nil standing for the default agent, else the last pick.  MODEL, when
chosen, runs VARIANT, else the variant the service saved for it (see
`drover-opencode--chosen-variant'); a VARIANT alone applies to the model
`drover-opencode--resolve' finds in DEFAULTS, the data of
`drover-opencode--fetch-defaults' or nil: the pin, else the last pick,
else the default model.  DIRECTORY defaults to that of DEFAULTS."
  (cond
   (model (drover-opencode-model-ref
           model (drover-opencode--chosen-variant model variant (or directory (plist-get defaults :directory)))))
   ((null variant) nil)
   (t (when-let* ((resolved (plist-get (drover-opencode--resolve defaults agent nil nil) :model)))
        (drover-opencode-model-ref resolved variant)))))

(defun drover-opencode--create (directory engine options then else)
  "Start an OpenCode session in DIRECTORY with start OPTIONS, and display it.
With :hidden in OPTIONS, its buffer is made but not displayed.
ENGINE must be `opencode', the one engine the backend starts.  The
session runs the agent of OPTIONS when DIRECTORY has it as an agent
a session can run, else the default agent, named so that the agent's
reminder is stored before the first prompt; and the model of
`drover-opencode--new-session-model'.  The agent catalog is waited for
at most `drover-opencode-timeout' seconds, and so is the session, both
asynchronously.  THEN receives the new `drover-session' once its buffer
exists, ELSE a message.  The backend's :create."
  (let* ((agent (plist-get options :agent))
         (agent (and agent (not (string-empty-p agent)) agent))
         (title (plist-get options :title))
         (title (and title (not (string-empty-p title)) title))
         (timer nil)
         (settle (drover-opencode--once
                  (lambda (function value)
                    (when timer (cancel-timer timer))
                    ;; Called back from a timer or a process.
                    (drover-with-reporting "OpenCode session start"
                      (funcall function value))))))
    (cl-flet ((fail (message) (funcall settle else message)))
      (if (not (eq engine 'opencode))
          (fail (format "OpenCode sessions run OpenCode, not %s" (drover-engine-label engine)))
        (condition-case err
            (drover-opencode--catalog-fetch
             'agent directory
             (lambda (catalog)
               (condition-case err
                   (progn
                     ;; A catalog that did not arrive proves nothing about the agent.
                     (when (and agent catalog
                                (not (seq-find (lambda (entry) (equal (alist-get 'id entry) agent))
                                               (opencode-primary-agents directory))))
                       (drover-warn "%s has no primary OpenCode agent %s; starting its default one"
                                    (abbreviate-file-name directory) agent)
                       (setq agent nil))
                     ;; A session created without an agent runs the default one but
                     ;; stores none, so that agent's reminder would be stored only
                     ;; after the first step, whose thinking then no longer matches
                     ;; the next request.
                     (when (and (not agent) catalog)
                       (setq agent (opencode-default-agent directory)))
                     (setq timer (run-at-time drover-opencode-timeout nil
                                              #'fail "Timed out waiting for the new OpenCode session"))
                     (opencode-session-create
                      :directory directory :title title :agent agent
                      :model (drover-opencode--new-session-model
                              (plist-get options :defaults) agent
                              (plist-get options :model) (plist-get options :variant) directory)
                      :no-display (plist-get options :hidden)
                      :callback (lambda (info)
                                  (funcall settle then
                                           (drover-opencode--session-of
                                            opencode-session-id (or (alist-get 'title info) title)
                                            default-directory)))
                      :else (lambda (error) (fail (opencode-error-describe error)))))
                 (error (fail (drover-error-message err))))))
          (error (fail (drover-error-message err))))))))

(defun drover-opencode--options (session)
  "Return the model and variant SESSION runs, as (:model MODEL :variant VARIANT).
They are read from its buffer, else from the registry, and the cached
catalogs of its directory, never fetched: a model the catalog lacks
carries its identifiers only.  The variant is the one the model
reference names, else the model's default.  Nil when the model is
unknown.  The backend's :options."
  (let* ((buffer (drover-opencode--buffer session))
         (ref (if buffer
                  (buffer-local-value 'opencode-session-model buffer)
                (plist-get (opencode-state-get (drover-session-id session)) :model)))
         (directory (if buffer
                        (buffer-local-value 'default-directory buffer)
                      (or (drover-session-directory session) default-directory))))
    (when-let* ((ref)
                (model (if-let* ((info (opencode-model-info ref directory)))
                           (drover-opencode-model info (opencode-catalog 'provider directory))
                         (drover-opencode--ref-model ref))))
      (list :model model
            :variant (or (drover-opencode--ref-variant ref) (drover-model-default-variant model))))))

;;;; Searching what was said

(declare-function opencode-search "opencode-sessions" (query &rest arguments))
(declare-function opencode-search-sessions "opencode-sessions" (query &rest arguments))

(defconst drover-opencode-search-limit 100
  "Matches at most one search of OpenCode's sessions asks the service.
The most a page holds: the search asks one page, the best matches first.")

(defun drover-opencode--search-project (name)
  "Return the identifier of the one project of the service named NAME, or nil.
Nil too when several projects bear that name."
  (when name
    (let ((ids (delq nil (mapcar (lambda (project)
                                   (and (equal (ignore-errors (opencode-project-name project)) name)
                                        (alist-get 'id project)))
                                 drover-opencode--projects))))
      (and ids (null (cdr ids)) (car ids)))))

(defun drover-opencode--search-match (match)
  "Return the match of drover's search MATCH of `opencode-search' tells, or nil.
MATCH names a session by :session-id, with a :snippet around the match
in the message :message-id, both absent for a session matching only by
what it lacks."
  (when-let* (((listp match))
              (id (plist-get match :session-id))
              ((stringp id)))
    (list :key (cons 'opencode id)
          :snippet (plist-get match :snippet)
          :position (plist-get match :message-id))))

(defun drover-opencode--search (query scope callback)
  "Search what was said in OpenCode's sessions for QUERY, for CALLBACK.
QUERY is read as `drover-query-parse' tells, over each session as a
whole, which the service evaluates itself (`opencode-search-sessions'):
its prompts and replies, in the archived sessions unless SCOPE leaves
them out (:archived nil), in those of the project the filter of SCOPE
names when one project bears that name, a page of the best matching
sessions.  A service older than that route searches by message
\\(`opencode-search'), a QUERY of one term held, and fails any other,
saying it predates it; one without any search searches nothing and
tells nothing; one refusing or failing is a failure.  Without
`opencode-search', nothing is searched.  The backend's :search."
  (when-let* (((fboundp 'opencode-search))
              (parsed (drover-query-parse query))
              ((not (plist-get parsed :error)))
              (expression (plist-get parsed :expression)))
    (let* ((project (drover-opencode--search-project (plist-get (plist-get scope :filter) :project)))
           (arguments (append (list :limit (min drover-opencode-search-limit
                                                (or (plist-get scope :limit) drover-opencode-search-limit)))
                              (and (not (plist-get scope :archived)) (list :archived nil))
                              (and project (list :project project))))
           (cancel nil)
           (fell-back nil)
           (by-message
            (lambda ()
              (setq fell-back t)
              (if-let* ((term (drover-query-single-term expression)))
                  (setq cancel (drover-opencode--search-by (drover-query-string term) #'opencode-search
                                                           arguments callback nil))
                (funcall callback (list :failure "the OpenCode service predates searching whole sessions: update it"))))))
      (if (fboundp 'opencode-search-sessions)
          (let ((sessions (drover-opencode--search-by (drover-query-string expression) #'opencode-search-sessions
                                                      arguments callback (lambda () (funcall by-message)))))
            ;; Unless it answered at once, the search by message following.
            (unless fell-back
              (setq cancel sessions)))
        (funcall by-message))
      (lambda ()
        (setq by-message #'ignore)
        (when (functionp cancel)
          (funcall cancel))))))

(defun drover-opencode--search-by (text search arguments callback unsupported)
  "Search for TEXT with SEARCH and ARGUMENTS, telling CALLBACK.
SEARCH is `opencode-search' or `opencode-search-sessions'.  A service
without it calls UNSUPPORTED when non-nil, else tells CALLBACK it is
done.  Return the function cancelling it."
  (apply search text
             :then (lambda (matches _info)
                 (funcall callback (seq-keep #'drover-opencode--search-match matches))
                     (funcall callback 'done))
             :else (lambda (reason message)
                 (cond ((not (eq reason 'unsupported))
                        (funcall callback (list :failure (format "%s" message))))
                       (unsupported (funcall unsupported))
                       (t (funcall callback 'done))))
         arguments))

(defun drover-opencode--goal-command (session action text then else)
  "Run the service's /goal in SESSION, then call THEN, or ELSE with a message.
ACTION is `set', TEXT being the objective, or `pause', `resume' or
`clear'.  Run as the session's own slash command, past any draft, in
its buffer, opened without display when it has none, as a scheduled
prompt is submitted.  The backend's :goal-command."
  (let ((settled nil))
    (cl-flet ((settle (function &rest arguments)
                (unless settled
                  (setq settled t)
                  (drover-with-reporting "OpenCode goal"
                    (apply function arguments)))))
      (drover-opencode--in-buffer
       session
       (lambda ()
         (opencode-session-command
          "goal" (if (eq action 'set) text (symbol-name action))
          :accept-thinking-loss drover-opencode-accept-thinking-loss
          :then (lambda (_) (settle then))
          :else (lambda (error) (settle else (opencode-error-describe error)))))
       (lambda (message) (settle else message))))))

(defun drover-opencode--goal-state (session callback)
  "Fetch where the service's /goal of SESSION stands, then call CALLBACK.
CALLBACK gets a plist: :status, `active', `paused' or `complete', nil
without a goal; :rounds and :max-rounds, the continuations sent since
it was set or resumed and their limit; :reason, why it last changed,
bounded; or (:failure MESSAGE), as from a service without /goal.
Through the plugin's RPC, `opencode.goal' `get'.  The backend's
:goal-state."
  (opencode-request
   'post "/api/rpc/opencode.goal/get"
   :body `((input . ((sessionID . ,(drover-session-id session)))))
   :directory (drover-session-directory session) :buffer nil :timeout 20
   :then (lambda (response)
           (drover-with-reporting "OpenCode goal"
             (let* ((data (opencode-request-data response))
                    (goal (and (consp data) (alist-get 'output data))))
               (funcall callback
                        (if (consp goal)
                            (list :status (pcase (alist-get 'status goal)
                                            ("active" 'active) ("paused" 'paused) ("complete" 'complete))
                                  :rounds (and (numberp (alist-get 'rounds goal)) (alist-get 'rounds goal))
                                  :max-rounds (and (numberp (alist-get 'maxRounds goal)) (alist-get 'maxRounds goal))
                                  :reason (drover-bound-line (alist-get 'reason goal)))
                          (list :status nil))))))
   :else (lambda (error)
           (drover-with-reporting "OpenCode goal"
             (funcall callback (list :failure (opencode-error-describe error)))))))

;;;; Automations

;; The service's automations, which the list of scheduled prompts shows
;; (see `drover-automations').  They are read exactly, so that what a
;; program is given goes back to the service as it came when one is
;; replaced (see `opencode-automation-replace').

(defun drover-opencode--automations-refusal ()
  "Return why the local service is not asked about its automations now, or nil.
An opencode.el without their calls; or a service whose events do not
come, as one stopped on purpose: a request would start it again, and
automations are read on a timer."
  (cond ((not (fboundp 'opencode-automations))
         "this opencode.el knows no automations: update it")
        ((not (opencode-events-connected-p))
         "its service is not connected")))

(defun drover-opencode--automation-failure (error)
  "Return why the service refused or failed, from ERROR, an `opencode-error'.
What the service said of a request it refused, as that a time is past;
otherwise the request and how it failed."
  (let ((status (opencode-error-status error))
        (message (opencode-error-message error)))
    (if (and (integerp status) (<= 400 status 499) (stringp message) (not (string-blank-p message)))
        message
      (opencode-error-describe error))))

(defun drover-opencode--json-text (value)
  "Return VALUE, JSON the service told, read exactly, as text, or nil."
  (ignore-errors
    ;; In an array, since older Emacs encode no scalar alone.
    (substring (decode-coding-string (json-serialize (vector value)) 'utf-8) 1 -1)))

(defun drover-opencode--automation-time (milliseconds)
  "Return MILLISECONDS, a time of an automation, in seconds, or nil."
  (and (numberp milliseconds) (/ milliseconds 1000.0)))

(defun drover-opencode--automation (info)
  "Return INFO, an automation as the service tells it, as drover takes one.
A plist, as the :automations of `drover-register-backend' describes
it."
  (let-alist info
    (list :id .id
          :name .name
          :status .status
          :trigger (list :type .trigger.type
                         :value (pcase .trigger.type
                                  ("at" .trigger.at)
                                  ("every" .trigger.every)
                                  ("cron" .trigger.cron)
                                  ("event" (format "%s of %s" .trigger.event .trigger.server)))
                         :zone .trigger.tz)
          :zone .tz
          :action (list :type .action.type
                        :text (pcase .action.type
                                ("prompt" .action.prompt)
                                ("code" .action.code)
                                ("shell" .action.command))
                        :to (cond ((and (stringp .action.to.session) (equal .action.to.session .sessionID))
                                   "the session that created it")
                                  ((stringp .action.to.session) (concat "the session " .action.to.session))
                                  ((stringp .action.to.subagent)
                                   (format "a new %s subagent, each run" .action.to.subagent)))
                        :args (and (assq 'args .action) (drover-opencode--json-text .action.args)))
          :session (and (stringp .sessionID) .sessionID)
          :engine 'opencode
          :conversation (and (stringp .sessionID) .sessionID)
          :directory .directory
          :next (drover-opencode--automation-time .nextDueAt)
          :expires (drover-opencode--automation-time .expires)
          :last (drover-opencode--automation-time .lastRunAt)
          :created (drover-opencode--automation-time .time.created)
          :updated (drover-opencode--automation-time .time.updated)
          :runs .runCount
          :outcome .lastOutcome
          :output .lastOutput
          :state (and (assq 'state info) (drover-opencode--json-text .state)))))

(defun drover-opencode--automations (then else)
  "Read the automations the local service keeps; call THEN with them, or ELSE.
THEN gets them as `drover-opencode--automation' tells each, ELSE a line.
A service without automations, an older one, keeps none.  The backend's
:automations."
  (if-let* ((why (drover-opencode--automations-refusal)))
      (funcall else why)
    (opencode-automations
     (lambda (automations)
       (funcall then (mapcar #'drover-opencode--automation automations)))
     (lambda (error)
       (if (eql (opencode-error-status error) 404)
           (funcall then nil)
         (funcall else (drover-opencode--automation-failure error)))))))

(defun drover-opencode--automation-body (body changes)
  "Return BODY, which creates an automation again, with CHANGES made to it.
BODY is as `opencode-automation-body' returns it.  CHANGES is a plist,
as the `replace' of `drover-automations-ask' takes it: :name; :trigger,
\(:type TYPE :value LINE :zone ZONE), a time, an interval or a cron;
:text, what its action runs, the action otherwise as it is; and
:expires, when given, a time as the service reads one, or nil for
never.  Signal an error when CHANGES tell no trigger the service
creates."
  (let* ((trigger (plist-get changes :trigger))
         (type (plist-get trigger :type))
         (value (plist-get trigger :value))
         (zone (plist-get trigger :zone))
         (action (copy-alist (alist-get 'action body)))
         (text (plist-get changes :text))
         (kept (seq-remove (lambda (pair) (memq (car pair) '(name trigger action expires))) body)))
    (unless (and (memq type '(at every cron)) (stringp value) (not (string-blank-p value)))
      (error "A trigger is a time, an interval or a cron"))
    (unless (and (stringp text) (not (string-blank-p text)))
      (error "An automation runs a prompt, a program or a command"))
    (setf (alist-get (pcase (alist-get 'type action)
                       ("code" 'code)
                       ("shell" 'command)
                       (_ 'prompt))
                     action)
          text)
    `(,@kept
      (name . ,(plist-get changes :name))
      (trigger (type . ,(symbol-name type))
               (,type . ,value)
               ,@(and (stringp zone) (not (string-blank-p zone)) `((tz . ,zone))))
      (action . ,action)
      ,@(if (plist-member changes :expires)
            (and (stringp (plist-get changes :expires)) `((expires . ,(plist-get changes :expires))))
          (and (alist-get 'expires body) `((expires . ,(alist-get 'expires body))))))))

(defun drover-opencode--automation-act (id action arguments then else)
  "Have the local service do ACTION on its automation ID; call THEN, or ELSE.
ACTION is `pause', `resume', `run', `delete', or `replace' with
ARGUMENTS, the changes (see `drover-opencode--automation-body').  THEN
gets the automation as it is then, as `drover-opencode--automation'
tells it, nil once deleted, and a note, a line or nil, telling what did
not follow a replacement; ELSE a line.  The backend's :automation-act."
  (let ((ok (lambda (info &optional note)
              (funcall then (drover-opencode--automation info) note)))
        (failed (lambda (error)
                  (funcall else (drover-opencode--automation-failure error)))))
    (if-let* ((why (drover-opencode--automations-refusal)))
        (funcall else why)
      (pcase action
        ('pause (opencode-automation-pause id ok failed))
        ('resume (opencode-automation-resume id ok failed))
        ('run (opencode-automation-run id ok failed))
        ('delete (opencode-automation-delete id (lambda () (funcall then nil nil)) failed))
        ('replace (opencode-automation-replace
                   id (lambda (body) (drover-opencode--automation-body body arguments)) ok failed))
        (_ (funcall else (format "no action %s on an automation" action)))))))

(defun drover-opencode--register ()
  "Register the `opencode' backend."
  (apply
   #'drover-register-backend
   'opencode
   (drover-opencode--localize
    (list
     :label "OpenCode"
     :start #'drover-opencode--start
     :sessions #'drover-opencode--sessions
     :session #'drover-opencode--session-by-id
     :archived-session #'drover-opencode--archived-session
     ;; Registry, buffers, catalogs and projects: all but the branches.
     :reports-changes t
     :open #'drover-opencode--open
     :respond #'drover-opencode--respond
     :requests #'drover-opencode--requests
     :answer #'drover-opencode--answer
     :dismiss #'drover-opencode--dismiss
     :dismiss-confirms t
     :interrupt #'drover-opencode--interrupt
     :interrupt-confirms t
     :first-prompt #'drover-opencode--first-prompt
     :first-reply #'drover-opencode--first-reply
     :pending-prompts #'drover-opencode--pending-prompts
     :edit-pending #'drover-opencode--edit-pending
     :withdraw-pending #'drover-opencode--withdraw-pending
     :supports #'drover-opencode--supports
     :archive #'drover-opencode--archive
     :archive-confirms t
     :unarchive #'drover-opencode--unarchive
     :unarchive-confirms t
     :archived #'drover-opencode--archived
     :mark-seen #'drover-opencode--mark-seen
     :mark-seen-confirms t
     :preview #'drover-opencode--preview
     :recap #'drover-opencode--recap
     :new #'drover-opencode--new
     :buffer #'drover-opencode--buffer
     :close #'drover-opencode--close
     :rename #'drover-opencode--rename
     :delete #'drover-opencode--delete
     :delete-confirms t
     :fork #'drover-opencode--fork
     :fork-hidden #'drover-opencode--fork-hidden
     :compact #'drover-opencode--compact
     :history #'drover-opencode--history
     :search #'drover-opencode--search
     :prefetch #'drover-opencode--prefetch
     ;; Only a service of the fork lists them.
     :caches #'opencode-state-cache-supported-p
     :engines '(opencode)
     :create #'drover-opencode--create
     :check #'drover-opencode--check
     :waits #'drover-opencode--waits
     :apply-options #'drover-opencode--apply-options
     :send #'drover-opencode--send
     :commands #'drover-opencode--commands
     :command #'drover-opencode--command
     :options #'drover-opencode--options
     :blocker #'drover-opencode--blocker
     :submit #'drover-opencode--submit
     :shell-calls #'drover-opencode--shell-calls
     ;; Files of a prompt of another host, saved here, and those of this host's prompts going there.
     :attach-file #'drover-opencode--attach-file
     :attachment-file #'drover-opencode--attachment-file
     :notice #'drover-opencode--notice
     ;; The service tells every prompt, whichever client sent it.
     :prompts-told t
     :user-prompts #'drover-opencode--user-prompts
     :goal-command #'drover-opencode--goal-command
     :goal-state #'drover-opencode--goal-state
     :automations #'drover-opencode--automations
     :automation-act #'drover-opencode--automation-act
     :ready #'drover-opencode--ready)))
  (drover-register-resumer 'opencode 'opencode (drover-opencode--here #'drover-opencode-resume)
                           :by-id t :async t))

(drover-opencode--register)

;;;; Session buffers

(defun drover-opencode--session-of (id &optional title directory parent)
  "Return the drover session ID of the OpenCode backend.
A session the registry does not list, such as an old or archived one,
is described by TITLE, DIRECTORY and PARENT, its parent's ID, as an
idle session, archived when the registry knows it is."
  (or (drover-find 'opencode id)
      (drover-session-create :backend 'opencode :id id :engine 'opencode :engine-id id
                             :title title :directory directory :parent parent
                             :archived (plist-get (opencode-state-get id) :archived))))

(defun drover-opencode--buffer-session ()
  "Return the session of the current OpenCode session buffer, or nil.
Nil in a session buffer of another host's service, whose session drover
knows through that host (see `drover-remote-mode')."
  (when (and opencode-session-id (not (bound-and-true-p opencode--buffer-service)))
    (drover-opencode--session-of opencode-session-id
                                 (alist-get 'title opencode-session-info)
                                 default-directory
                                 (alist-get 'parentID opencode-session-info))))

(defun drover-opencode--move-session ()
  "Move this session to another directory, of the host its service runs on.
`opencode-session-move' reads it, among another host's directories for
a session of that host's service; an opencode.el without it moves only
this host's sessions, with `cd'."
  (interactive)
  (call-interactively (if (fboundp 'opencode-session-move) #'opencode-session-move #'cd)))

(defun drover-opencode--clear-input ()
  "Erase the input being written at the prompt of this session buffer.
Everything after the process mark goes; \\[undo] brings it back."
  (interactive)
  (let ((process (get-buffer-process (current-buffer))))
    (unless process
      (user-error "No prompt in this buffer"))
    (let ((start (marker-position (process-mark process))))
      (when (< start (point-max))
        (delete-region start (point-max))))))

(defun drover-opencode--compact-session ()
  "Compact the conversation of this session."
  (interactive)
  (unless opencode-session-id
    (user-error "Not in an OpenCode session"))
  (opencode-session-compact opencode-session-id))

(defun drover-opencode--session-model-catalog ()
  "Return the model offerings of this session's service and directory.
Keep the buffer's service binding: a relayed session reads its owner's
catalogs, whereas the engine's model source reads the local service."
  (opencode--require-session)
  (drover-opencode--catalog-models (opencode-catalog-wait 'model)
                                   (opencode-catalog-wait 'provider)))

(defun drover-opencode--select-offering (models options)
  "Apply independent OPTIONS to this session using its native MODELS.
Keep its explicitly chosen effort when the new offering supports it,
translating the variant name; otherwise take the offering's default."
  (let* ((current (drover-opencode--ref-model opencode-session-model models))
         (variant (drover-opencode--ref-variant opencode-session-model))
         (resolved (drover-selection-resolve 'opencode options
                                             (list :model current :variant variant) models t)))
    (when-let* ((failure (plist-get resolved :failure)))
      (user-error "%s" failure))
    (when-let* ((model (plist-get (plist-get resolved :options) :model)))
      (let* ((effort (and variant
                          (or (drover-selection-effort (assq variant (drover-model-variants current)))
                              variant)))
             (native (and effort (drover-selection-variant model effort))))
        (opencode-switch-model (drover-opencode-model-ref model native))))))

(defun drover-opencode--choose-model ()
  "Choose this session's logical model, independently of its provider.
Its current provider is preferred when it offers that model."
  (interactive)
  (let* ((models (drover-opencode--session-model-catalog))
         (choices (drover-selection-models (list (cons 'opencode models))))
         (current (drover-opencode--ref-model opencode-session-model models))
         (default (and current
                       (seq-find (lambda (model) (equal (drover-model-id model) (drover-selection-id current)))
                                 choices))))
    (unless choices (user-error "This session's service offers no models"))
    (when-let* ((model (drover-read-model default default-directory (lambda () choices) t)))
      (drover-opencode--select-offering models (list :selection t :model model)))))

(defun drover-opencode--choose-provider ()
  "Choose the serving provider of this session's current logical model."
  (interactive)
  (let* ((models (drover-opencode--session-model-catalog))
         (current (or (drover-opencode--ref-model opencode-session-model models)
                      (user-error "Choose a model first")))
         (candidates (drover-selection-providers (list (cons 'opencode models))
                                                 (drover-selection-id current)))
         (default (car (rassoc (drover-selection-provider 'opencode current) candidates))))
    (unless candidates (user-error "This session's service offers no provider for its model"))
    (let ((choice (completing-read "Provider: " (drover--completion-table candidates 'drover-provider)
                                   nil t nil nil default)))
      (drover-opencode--select-offering models
                                        (list :selection t :provider (cdr (assoc choice candidates)))))))

(defconst drover-opencode--prompt-actions
  '((send . opencode-send-input)
    (clear . drover-opencode--clear-input)
    (attach . opencode-attach)
    (slash . opencode-insert-slash-command)
    (mention . opencode-mention-subagent)
    (revert . opencode-revert-to-point)
    (revert-cancel . opencode-revert-clear)
    (copy-block . opencode-yank-code-block)
    (agent . opencode-select-agent)
    (model . drover-opencode--choose-model)
    (provider . drover-opencode--choose-provider)
    (effort . opencode-select-variant)
    (directory . drover-opencode--move-session)
    (compact . drover-opencode--compact-session)
    (fork . opencode-fork-session)
    (last-answer . opencode-scroll-to-last-response-start)
    (open-link . opencode-open-link-at-point)
    (schedule . drover-opencode-schedule-input))
  "The prompt actions of OpenCode session buffers, as (ACTION . COMMAND).")

(defun drover-opencode--setup-session-buffer ()
  "Tell drover the session and the prompt actions of this session buffer.
The session of a buffer of another host's service is that host's,
which drover's remote layer tells."
  (drover-with-reporting "OpenCode buffer"
    (unless (bound-and-true-p opencode--buffer-service)
      (setq-local drover-session-at-point-function #'drover-opencode--buffer-session))
    (pcase-dolist (`(,action . ,command) drover-opencode--prompt-actions)
      (drover-prompt-define action command))))

(defun drover-opencode--teardown-session-buffer ()
  "Undo `drover-opencode--setup-session-buffer' in this buffer."
  (when (eq drover-session-at-point-function #'drover-opencode--buffer-session)
    (kill-local-variable 'drover-session-at-point-function))
  ;; Actions others defined in the buffer stay.
  (pcase-dolist (`(,action . ,command) drover-opencode--prompt-actions)
    (when (eq (alist-get action drover-prompt-actions) command)
      (drover-prompt-define action nil))))

;;;; Earlier prompts

(defun drover-opencode--prompt-text (text)
  "Return TEXT, a prompt as `opencode-old-input' returns one, for drover's prompt.
The labels carrying an attachment, as their `opencode-sent-attachment'
property, carry it in drover's prompt (see
`drover-prompt-attachment-label'), for OpenCode sessions; the rest is
text."
  (let ((pos 0)
        (length (length text))
        (parts nil))
    (while (< pos length)
      (let ((attachment (get-text-property pos 'opencode-sent-attachment text))
            (next (or (next-single-property-change pos 'opencode-sent-attachment text) length)))
        (push (if attachment
                  (drover-prompt-attachment-label (substring-no-properties text pos next)
                                                  'opencode attachment)
                (substring-no-properties text pos next))
              parts)
        (setq pos next)))
    (apply #'concat (nreverse parts))))

(defun drover-opencode-edit-old-input (text buffer)
  "Put TEXT, a prompt of OpenCode session BUFFER, in drover's prompt.
The prompt shows, set to go to BUFFER's session, which the prompt's
send then reaches without the picker (see `drover-prompt-edit-for').
Its attachments go with it, each on its label, files, subagents and
skills, sent with the prompt to OpenCode sessions; to other sessions,
their labels go as text.  A withdrawn prompt goes there through it
\(see `drover-opencode-edit-withdrawn')."
  (require 'drover-prompt)
  (let ((session (with-current-buffer buffer
                   (or (drover-opencode--buffer-session)
                       (and (bound-and-true-p opencode--buffer-service)
                            (drover-session-at-point t))
                       (user-error "Not an OpenCode session buffer")))))
    (drover-prompt-edit-for session (drover-opencode--prompt-text text))))

(defun drover-opencode-quote-old-input (text buffer)
  "Quote TEXT, BUFFER's line at point or its region, in drover's prompt.
BUFFER is an OpenCode session buffer, where this does what
`drover-prompt-dwim' does, the line linked as it links it, but quotes
the text as opencode.el picked it: as the transcript shows it, what
its overlays hide left out, such as the blocks of a collapsed group or
the hidden prompt string (see `opencode-transcript-text').  For
`opencode-old-input-function', which drover sets to it when nil, so
that RET anywhere in a session's transcript, on an earlier prompt, the
agent's text or a block's summary, does what \\[drover-dispatch] \" does: on a
row of the table of the session's items, it quotes the item, as the
side list does (see `drover-opencode--items-quote').  Set that option
to `opencode-put-old-input' to put the text in the session's input."
  (require 'drover-prompt)
  (with-current-buffer buffer
    (drover-prompt-add-context (substring-no-properties text))))

(defun drover-opencode-edit-withdrawn (text buffer)
  "Put TEXT, a prompt withdrawn from OpenCode session BUFFER, in drover's prompt.
It goes there as `drover-opencode-edit-old-input' puts it, attachments
included, set to go to BUFFER's session, once the service cancelled it.
For `opencode-withdrawn-prompt-function', which drover sets to it when
nil, so that a prompt withdrawn, from its buffer or from drover's menu
\(`drover-edit-pending-prompt'), is edited in drover's prompt; set that
option to `opencode-put-old-input' to edit it in the session's input."
  (drover-with-reporting "withdrawn prompt"
    (if-let* ((id (buffer-local-value 'opencode-session-id buffer))
              (withdrawal (gethash id drover-opencode--withdrawals)))
        ;; Withdrawn for another host, which edits it.
        (push text (car withdrawal))
      (drover-opencode-edit-old-input text buffer))))

;;;; Briefs

(defun drover-opencode-brief ()
  "Return the brief of the session of the current OpenCode buffer, or nil.
What a model wrote of where the whole session stands, a string, else of
its last turn, (LINE . RECAP) (see `drover-brief-of-buffer'): of this
host's session as `drover-summary-mode' writes it, of another host's as
its owner did.  For `opencode-session-summary-function', which drover
sets to it when nil, so that session buffers show it just above their
input while idle, after the request while it waits for the user, and
anew as it changes."
  (drover-with-reporting "OpenCode brief"
    (drover-brief-of-buffer #'opencode-session-summary-update)))

(defun drover-opencode--show-briefs ()
  "Have every OpenCode session buffer show its brief anew."
  (when (fboundp 'opencode-session-summary-update)
    (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
      (drover-with-reporting "OpenCode brief"
        (opencode-session-summary-update buffer)))))

;;;; Key hints

(defconst drover-opencode--commands
  '((opencode-respond . drover-respond)
    (opencode-revert-clear . drover-prompt-revert-cancel)
    (opencode-interrupt . drover-interrupt))
  "Commands of opencode.el that its hints name, and drover's commands for them.")

(defun drover-opencode--command-keys (command)
  "Return the keys of `drover-dispatch' running opencode.el COMMAND, or nil.
They are the global key of the menu followed by the key of the entry,
such as \"C-\\=' A\" (see `drover-dispatch-keys').  For
`opencode-command-keys-function'."
  (when-let* ((drover (alist-get command drover-opencode--commands)))
    (drover-dispatch-keys drover)))

;;;; The list of items, shown where it was given

;; A session's agent gives drover its list of items with the tool
;; drover-session-items-set (see `drover-anvil'), and writes nothing
;; after: drover shows the list in the conversation, as the table of
;; `drover-items-table', which the user reads and quotes from there.
;; In an OpenCode buffer, the table is what the call shows as its
;; result (opencode.el's `opencode-tool-result-functions'): open while
;; its turn is the latest, then closed with its turn as any other call,
;; and shown again when the call is opened.  The line of the call tells
;; how many items it gave rather than the items themselves, its
;; arguments (`drover-opencode--items-summary').
;;
;; The service tells a client nothing of what a tool called from a code
;; mode program returned, and an Anvil tool is called so.  So the table
;; is not the call's answer: it is the list as drover holds it now,
;; shown under the last call in the buffer that gave the session's own
;; list as a whole, and drawn again as that list changes, in the
;; buffers of its session alone.  A call gives a list as a whole when
;; it adds an item or gives every item the list holds; one updating
;; some items of a longer list shows nothing, and leaves the table
;; where it is (see `drover-items-call-whole-p').  A call in the turn of
;; a command listing the items, as /threads, shows it whatever items it
;; gave (`drover-items-list-commands'): the buffer tells that turn by
;; its prompt, the command's line.
;; One table shows in a buffer, where the list was last given; the
;; calls before it show as any other.  The list of a session of another
;; host, shown here in a buffer of that host's service, is the one that
;; host told, read from it when it was not yet.

(defcustom drover-opencode-items-tools '("anvil-tools_drover-session-items-set")
  "The names OpenCode gives the tool drover-session-items-set.
A tool of an MCP server is named after the server, as OpenCode's
configuration names it, then the tool: SERVER_TOOL.  A call a code mode
program makes is named alike.  The calls of these tools show the list
they gave, as a table, in the session's buffer (see
`drover-opencode--items-result')."
  :type '(repeat string)
  :group 'drover)

(defvar drover-opencode--items-timer nil
  "The timer drawing again the calls that show a list of items, or nil.")

(defvar drover-opencode--items-buffers nil
  "The OpenCode buffers whose calls showing a list are to be drawn again.")

(defun drover-opencode--items-ids (input)
  "Return the number each item INPUT gives has, nil for one without, as a list.
INPUT is a call's, as opencode.el reads it: its items are an array of
objects, or a string holding one in JSON, as some clients send arrays."
  (let ((items (alist-get 'items input)))
    (when (stringp items)
      (setq items (condition-case nil
                      (json-parse-string items :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil)
                    (error nil))))
    (mapcar (lambda (item)
              (let ((id (and (consp item) (alist-get 'id item))))
                (cond ((natnump id) id)
                      ((and (stringp id) (string-match-p "\\`[0-9]+\\'" id)) (string-to-number id)))))
            (and (sequencep items) (append items nil)))))

(defun drover-opencode--turn-prompt (position)
  "Return the text of the prompt whose turn holds POSITION, or nil.
The earlier prompt nearest before POSITION, as `opencode-old-input'
tells it: the command's line, such as \"/threads\", for a prompt a
command made.  Nil before the first prompt."
  (let ((end (if (and (> position (point-min))
                      (get-text-property (1- position) 'opencode-prompt))
                 position
               (previous-single-property-change position 'opencode-prompt))))
    (when (and end (> end (point-min)) (get-text-property (1- end) 'opencode-prompt))
      (opencode-old-input end))))

(defun drover-opencode--listing-turn-p (position)
  "Return non-nil when the turn holding POSITION lists the session's items.
Its prompt runs a command of `drover-items-list-commands', as /threads
\(see `drover-opencode--turn-prompt')."
  (drover-items-list-command-p (drover-opencode--turn-prompt position)))

(defun drover-opencode--items-shows-p (input session list &optional listing)
  "Return non-nil when a call given INPUT shows LIST, the list of SESSION.
INPUT is the call's, as opencode.el reads it.  The call gave SESSION's
own list, its key naming no other session, and gave it as a whole: it
added an item, or gave every item LIST held (see
`drover-items-call-whole-p'); or LISTING is non-nil, the call made in a
turn of a command listing the items, whatever it gave.  The rule of the
tool's answer, which a buffer never has for a call a code mode program
made."
  (let ((key (alist-get 'key input))
        (id (drover-session-id session)))
    (and (or (not (stringp key))
             (string-blank-p key)
             ;; As the tools name a session, on the host that runs it.
             (equal key (if (consp id)
                            (format "%s/%s" (car id) (cdr id))
                          (format "%s/%s" (drover-session-backend session) id))))
         (or listing
             (drover-items-call-whole-p list (drover-opencode--items-ids input))))))

(defun drover-opencode--items-calls (session)
  "Return the calls in this buffer that show SESSION's list.
Those that gave it as a whole, and those of a turn of a command listing
the items (see `drover-opencode--items-shows-p').  In order, each as
\(KEY . CHILD): the ID of its call, CHILD nil; or, for a call a code
mode program made, the ID of the program's call and the place of the
call among the program's.  None while `drover-items' cannot be loaded."
  (let ((calls nil)
        (list (and (require 'drover-items nil t) (drover-items-list-of session))))
    (dolist (overlay (sort (opencode-tool-blocks) :key #'overlay-start))
      (let ((data (opencode-block-data overlay)))
        (if (opencode-execute-container-p data)
            (seq-do-indexed
             (lambda (call index)
               (when (and (member (opencode-execute-call-name (alist-get 'tool call)) drover-opencode-items-tools)
                          (equal (alist-get 'status call) "completed")
                          (featurep 'drover-items)
                          (drover-opencode--items-shows-p (alist-get 'input call) session list
                                                          (drover-opencode--listing-turn-p (overlay-start overlay))))
                 (push (cons (plist-get data :key) index) calls)))
             (opencode-execute-calls (plist-get data :metadata)))
          (when (and (member (plist-get data :tool) drover-opencode-items-tools)
                     (equal (plist-get data :status) "completed")
                     (featurep 'drover-items)
                     (drover-opencode--items-shows-p (plist-get data :input) session list
                                                     (drover-opencode--listing-turn-p (overlay-start overlay))))
            (push (cons (plist-get data :key) nil) calls)))))
    (nreverse calls)))

(defconst drover-opencode--items-hint
  "On a row, `<left>` and `<right>` change where its item goes; `C-c C-c` applies the choices."
  "The line under the table of a list telling the keys of its rows.")

(defun drover-opencode--items-result (data)
  "Return the table of the list of this buffer's session for the call of DATA.
DATA is the data of a call's block (see `opencode-tool-result-functions').
The table of `drover-items-table', of the list as drover holds it now,
when the call is the last in the buffer that shows the session's list
\(see `drover-opencode--items-calls'); nil for any other call, and for a
session without a list.
Under the table, a line tells the keys of its rows (see
`drover-opencode-items-mode').  The list of a session of another host
is the one its host told: not read yet, it is asked for, and shows once
told."
  (when-let* ((session (drover-buffer-session (current-buffer)))
              ((equal (cons (plist-get data :key) (plist-get data :child))
                      (car (last (drover-opencode--items-calls session)))))
              ((require 'drover-items nil t)))
    (let ((list (drover-items-list-of session)))
      (when (and (null list) (drover-session-host session)
                 (featurep 'drover-remote) (require 'drover-remote-items nil t))
        (drover-remote-items-want (drover-session-key session)))
      (when-let* ((table (drover-items-table (plist-get list :items) t)))
        (concat table "\n\n" drover-opencode--items-hint)))))

(defun drover-opencode--items-summary (input)
  "Return the description of a call of drover-session-items-set given INPUT.
INPUT is the call's, as opencode.el reads it.  How many items the call
gave: the items themselves, the call's only argument most often, show
in the table under the call, and as the line of the call they are a row
of JSON."
  (let ((count (length (drover-opencode--items-ids input))))
    (if (eql count 1) "1 item" (format "%d items" count))))

;;;;; The keys of the table's rows

;; The user says where an item goes on its row of the table, as in the
;; side list: left and right turn it, C-c C-c applies the choices.  The
;; table is text a renderer wrote, drawn again whenever its list
;; changes, so no property of its text holds a keymap.  The keys are
;; those of a minor mode of the session's buffer, each bound through a
;; filter that gives the command on a row of the table alone: anywhere
;; else the key is looked up further, and is what it was.

(defconst drover-opencode--items-row-regexp "^[ \t]*[|│┃][ \t]*\\([0-9]+\\)[ \t]*[|│┃]"
  "Regexp matching the first line of a row of a table of items, its number.
Of the table as Markdown, and as drawn with box borders.")

(defconst drover-opencode--items-continued-regexp "^[ \t]*[|│┃][ \t]*[|│┃]"
  "Regexp matching a line of a row of a table after its first.
A renderer wraps a long cell over several lines, the number's cell
empty on all but the first.")

(defconst drover-opencode--items-line-regexp "^[ \t]*[|│┃├┠┣┌┏└┗╭╰+]"
  "Regexp matching a line of a table, a row's or a border's.")

(defun drover-opencode--items-number-at (position)
  "Return the number of the item whose row of a table holds POSITION, or nil.
By the text of the line: the number in its first cell, or in that of
the line above for a row wrapped over several lines."
  (save-excursion
    (let ((inhibit-field-text-motion t))
      (goto-char position)
      (beginning-of-line)
      (while (and (looking-at-p drover-opencode--items-continued-regexp)
                  (zerop (forward-line -1))))
      (and (looking-at drover-opencode--items-row-regexp)
           (string-to-number (match-string 1))))))

(defun drover-opencode--items-row-at (position)
  "Return the number of the item at POSITION in the table of this buffer, or nil.
POSITION is on a row of the expansion of a call of the tool giving a
list (see `drover-opencode-items-tools'): what a key of the table acts
on, and what makes it one of the table's."
  (when-let* (((bound-and-true-p opencode-tool-result-functions))
              (block (opencode-block-at position))
              ((member (plist-get (opencode-block-data block) :tool) drover-opencode-items-tools))
              ((>= position (overlay-end block))))
    (drover-opencode--items-number-at position)))

(defun drover-opencode--items-key (command)
  "Return COMMAND on a row of the table of a list of items, else nil.
The filter of the keys of `drover-opencode-items-mode-map': off the
table, the key is looked up further, as if the mode bound nothing."
  (and (drover-opencode--items-row-at (point)) command))

(defvar-keymap drover-opencode-items-mode-map
  :doc "Keys of the rows of the table of a list of items, in an OpenCode buffer.
Each is bound through `drover-opencode--items-key': it is a key of this
map on a row of the table alone."
  "<right>" '(menu-item "" drover-opencode-items-goes-next :filter drover-opencode--items-key)
  "<left>" '(menu-item "" drover-opencode-items-goes-previous :filter drover-opencode--items-key)
  "C-c C-c" '(menu-item "" drover-opencode-items-apply :filter drover-opencode--items-key))

(define-minor-mode drover-opencode-items-mode
  "Keys on the rows of the table of a list of items, in an OpenCode buffer.
\\<drover-opencode-items-mode-map>
With point on the row of an item, \\[drover-opencode-items-goes-next] and \\[drover-opencode-items-goes-previous] change where the
item goes, as in the side list of items: here, a subagent, a new
session, a fork, later.  \\[drover-opencode-items-apply] applies the choices of the list.
Anywhere else in the buffer, these keys are what they are without the
mode.  Rows of the table quoted in drover's prompt are quoted as their
items, whole (see `drover-opencode--items-quote')."
  :lighter nil
  :interactive nil
  (if drover-opencode-items-mode
      (unless (local-variable-p 'drover-prompt-quote-function)
        (setq-local drover-prompt-quote-function #'drover-opencode--items-quote))
    (when (eq (bound-and-true-p drover-prompt-quote-function) #'drover-opencode--items-quote)
      (kill-local-variable 'drover-prompt-quote-function))))

(defun drover-opencode--items-turn (step)
  "Have the item of the row at point go STEP places further.
The table is drawn again at once, point kept on the row."
  (let ((number (or (drover-opencode--items-row-at (point)) (user-error "No item at point")))
        (session (or (drover-buffer-session (current-buffer)) (user-error "This buffer shows no session"))))
    (require 'drover-items)
    (when (drover-items-turn session number step)
      (drover-opencode--items-redraw-soon (current-buffer))
      (drover-opencode--items-redraw))))

(defun drover-opencode-items-goes-next ()
  "Have the item of the row at point go to the next place.
Here, a subagent, a new session, a fork, later, then here again."
  (interactive nil drover-opencode-items-mode)
  (drover-opencode--items-turn 1))

(defun drover-opencode-items-goes-previous ()
  "Have the item of the row at point go to the place before."
  (interactive nil drover-opencode-items-mode)
  (drover-opencode--items-turn -1))

(defun drover-opencode-items-apply ()
  "Apply where the items of the list of this buffer's session go.
As the side list of items does (see `drover-items-apply-session')."
  (interactive nil drover-opencode-items-mode)
  (let ((session (or (drover-buffer-session (current-buffer)) (user-error "This buffer shows no session"))))
    (require 'drover-items)
    (drover-items-apply-session session)))

(defun drover-opencode--items-quote (start end)
  "Return the items of the rows of the table between START and END, quoted.
The value of `drover-prompt-quote-function' in a session's buffer: when
START and END are both in the table of a list of items, the items of
the rows between them, whole, as the side list of items quotes them
\(see `drover-items-quote'), whatever the renderer drew of a row; nil
anywhere else, where the buffer's text is quoted."
  (when-let* ((session (drover-buffer-session (current-buffer)))
              (block (opencode-block-at start))
              ((eq block (opencode-block-at end)))
              ((member (plist-get (opencode-block-data block) :tool) drover-opencode-items-tools))
              ((>= start (overlay-end block)))
              ((require 'drover-items nil t))
              (list (drover-items-list-of session)))
    (let ((numbers nil))
      (save-excursion
        (let ((inhibit-field-text-motion t))
          (goto-char start)
          (while (and (<= (line-beginning-position) end) (not (eobp)))
            (when-let* ((number (drover-opencode--items-number-at (point))))
              (cl-pushnew number numbers))
            (forward-line 1))))
      (drover-items-quote session list
                          (seq-filter (lambda (item) (memql (plist-get item :id) numbers))
                                      (plist-get list :items))))))

(defun drover-opencode--items-place (position)
  "Return where POSITION is in the table of this buffer, or nil off its rows.
As (NUMBER . OFFSET): the item of its row, and how far in its line."
  (when-let* ((number (drover-opencode--items-row-at position)))
    (cons number (- position (save-excursion
                               (let ((inhibit-field-text-motion t))
                                 (goto-char position)
                                 (line-beginning-position)))))))

(defun drover-opencode--items-find (place near)
  "Return the position PLACE names in the table drawn around NEAR, or nil.
PLACE is of `drover-opencode--items-place'.  The table is the run of
table lines holding NEAR, or beginning on the line after it: where a
point of the table drawn before is left."
  (save-excursion
    (let ((inhibit-field-text-motion t)
          (found nil))
      (goto-char near)
      (beginning-of-line)
      (unless (looking-at-p drover-opencode--items-line-regexp)
        (forward-line 1))
      (while (and (looking-at-p drover-opencode--items-line-regexp)
                  (zerop (forward-line -1))))
      (unless (looking-at-p drover-opencode--items-line-regexp)
        (forward-line 1))
      (while (and (not found) (looking-at-p drover-opencode--items-line-regexp))
        (if (and (looking-at drover-opencode--items-row-regexp)
                 (eql (string-to-number (match-string 1)) (car place)))
            (setq found (min (+ (point) (cdr place)) (line-end-position)))
          (when (not (zerop (forward-line 1)))
            (goto-char (point-max)))))
      found)))

(defun drover-opencode--items-redraw ()
  "Draw again the calls that show a list of items, in the buffers waiting for it.
Those of `drover-opencode--items-buffers': the last call of each shows
the list as it is now, the others show as any call.  A point on a row
of the table, the buffer's and each window's, stays on the row of its
item: the table is written anew, which leaves a point at its start."
  (drover-with-reporting "OpenCode items"
    (setq drover-opencode--items-timer nil)
    (let ((buffers drover-opencode--items-buffers))
      (setq drover-opencode--items-buffers nil)
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (let ((place (drover-opencode--items-place (point)))
                  (places (seq-keep (lambda (window)
                                      (when-let* ((place (drover-opencode--items-place (window-point window))))
                                        (cons window place)))
                                    (get-buffer-window-list buffer nil t))))
              (dolist (overlay (opencode-tool-blocks))
                (when (opencode-block-calls-p (opencode-block-data overlay) drover-opencode-items-tools)
                  (opencode-refresh-block overlay)))
              (when-let* ((place)
                          (position (drover-opencode--items-find place (point))))
                (goto-char position))
              (pcase-dolist (`(,window . ,place) places)
                (when-let* (((window-live-p window))
                            (position (drover-opencode--items-find place (window-point window))))
                  (set-window-point window position))))))))))

(defun drover-opencode--items-redraw-soon (buffer)
  "Draw again the calls of BUFFER that show a list of items, a moment later.
Several buffers, and several reasons for one, are drawn once."
  (cl-pushnew buffer drover-opencode--items-buffers)
  (unless (timerp drover-opencode--items-timer)
    (setq drover-opencode--items-timer (run-at-time 0.1 nil #'drover-opencode--items-redraw))))

(defun drover-opencode--items-changed (key)
  "Draw again the list of KEY where an OpenCode buffer shows it.
KEY is the key of a list, as `drover-items-changed-hook' tells it: the
buffers of the sessions whose list it is are drawn again, and no
other, so that a table the user reads changes only when its list did."
  (drover-with-reporting "OpenCode items"
    (when (and opencode-tool-result-functions (featurep 'drover-items))
      (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
        (when-let* ((session (drover-buffer-session buffer))
                    ((equal (drover-items--key session) key)))
          (drover-opencode--items-redraw-soon buffer))))))

(defun drover-opencode--items-replayed ()
  "Draw the calls showing a list again in this buffer, its transcript written.
Each call was the last as it was written: the last of them all shows
the list."
  (drover-with-reporting "OpenCode items"
    (drover-opencode--items-redraw-soon (current-buffer))))

(defun drover-opencode--items-block-finished (overlay)
  "Draw the calls showing a list again when block OVERLAY, finished, gave one.
The calls before it show a list no more."
  (drover-with-reporting "OpenCode items"
    (when (opencode-block-calls-p (opencode-block-data overlay) drover-opencode-items-tools)
      (drover-opencode--items-redraw-soon (overlay-buffer overlay)))))

(defun drover-opencode--items-install ()
  "Have the calls of drover-session-items-set show the list in OpenCode buffers.
Where opencode.el lets a package show what a tool returned (see
`opencode-tool-result-functions'); an older one shows the call as any
other.  Their lines tell how many items they gave (see
`drover-opencode--items-summary'), unless a function already describes
them in `opencode-tool-summary-functions'.  The rows of the table take
the keys of `drover-opencode-items-mode', in every session buffer."
  (when (boundp 'opencode-tool-result-functions)
    (dolist (tool drover-opencode-items-tools)
      (setf (alist-get tool opencode-tool-result-functions nil nil #'equal)
            #'drover-opencode--items-result)
      (unless (alist-get tool opencode-tool-summary-functions nil nil #'equal)
        (setf (alist-get tool opencode-tool-summary-functions nil nil #'equal)
              #'drover-opencode--items-summary)))
    (add-hook 'drover-items-changed-hook #'drover-opencode--items-changed)
    (add-hook 'opencode-session-replayed-hook #'drover-opencode--items-replayed)
    (add-hook 'opencode-blocks-finished-functions #'drover-opencode--items-block-finished)
    (add-hook 'opencode-session-mode-hook #'drover-opencode-items-mode)
    (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
      (with-current-buffer buffer
        (drover-opencode-items-mode 1)))))

(defun drover-opencode--items-uninstall ()
  "Undo `drover-opencode--items-install'."
  (when (boundp 'opencode-tool-result-functions)
    (setopt opencode-tool-result-functions
            (seq-remove (lambda (entry) (eq (cdr entry) #'drover-opencode--items-result))
                        opencode-tool-result-functions))
    (setopt opencode-tool-summary-functions
            (seq-remove (lambda (entry) (eq (cdr entry) #'drover-opencode--items-summary))
                        opencode-tool-summary-functions)))
  (remove-hook 'drover-items-changed-hook #'drover-opencode--items-changed)
  (remove-hook 'opencode-session-replayed-hook #'drover-opencode--items-replayed)
  (remove-hook 'opencode-blocks-finished-functions #'drover-opencode--items-block-finished)
  (remove-hook 'opencode-session-mode-hook #'drover-opencode-items-mode)
  (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
    (with-current-buffer buffer
      (drover-opencode-items-mode -1)))
  (when (timerp drover-opencode--items-timer)
    (cancel-timer drover-opencode--items-timer))
  (setq drover-opencode--items-timer nil
        drover-opencode--items-buffers nil))

;;;; Drafts, shown and edited where they were written

;; An agent writes a draft of a message through the tools
;; drover-draft-create and drover-draft-update (see `drover-drafts').
;; The last call of a draft in a session's buffer shows the draft as
;; drover holds it now, through opencode.el's
;; `opencode-tool-result-functions', its text one the user edits in
;; place (`opencode-editable'): the user's edits are kept as drover's,
;; and the agent's changes show as drover tells of them.  A call of a
;; code mode program reports neither its output nor its draft's number:
;; a call of drover-draft-update names its draft, and one of
;; drover-draft-create is the draft created of its text (its :origin),
;; the last such call the last such draft, and so on back.  A plan of
;; Terraform, made by drover-plan-create, shows likewise, by where it was
;; made, to read alone.  Keys on the draft act on it
;; (`drover-opencode-drafts-mode').

(declare-function drover-drafts--key "drover-drafts" (session))
(declare-function drover-drafts--list "drover-drafts" (key))
(declare-function drover-drafts--there-p "drover-drafts" (key))
(declare-function drover-drafts-get "drover-drafts" (key number))
(declare-function drover-drafts-origin "drover-drafts" (text))
(declare-function drover-drafts-to-text "drover-drafts" (draft))
(declare-function drover-drafts-kind-label "drover-drafts" (kind))
(declare-function drover-drafts-act "drover-drafts" (key number op arguments callback))
(declare-function drover-drafts--report "drover-drafts" (what))
(declare-function drover-drafts-send-now "drover-drafts" ())
(declare-function drover-drafts-approve-toggle "drover-drafts" ())
(declare-function drover-drafts-discard-at-point "drover-drafts" ())
(declare-function drover-drafts-remove-file-at-point "drover-drafts" ())
(declare-function drover-drafts-edit-recipients "drover-drafts" ())
(declare-function drover-drafts-file-lines "drover-drafts" (draft))
(declare-function drover-drafts-edit "drover-drafts" ())
(declare-function drover-drafts-plan-p "drover-drafts" (draft))
(declare-function drover-drafts-name "drover-drafts" (draft))
(declare-function drover-drafts-variables-text "drover-drafts" (draft))
(autoload 'drover-drafts-terraform-origin "drover-drafts-terraform")
(autoload 'drover-drafts-terraform-fontify "drover-drafts-terraform")
(declare-function drover-remote-drafts-want "drover-remote-drafts" (key))
(declare-function opencode-editable "opencode-render" (text &rest properties))
(declare-function opencode-editable-find "opencode-render" (id))
(declare-function opencode-editable-dirty-p "opencode-render" (overlay))
(declare-function opencode-editable-commit "opencode-render" (&optional overlay))
(defvar drover-drafts-at-point-function)
(defvar drover-opencode-drafts-mode-map)

(defcustom drover-opencode-drafts-tools
  '("anvil-tools_drover-draft-create" "anvil-tools_drover-draft-update" "anvil-tools_drover-plan-create")
  "The names OpenCode gives the tools writing drafts.
Those of drover-draft-create, drover-draft-update and
drover-plan-create, which makes a plan of Terraform.  The last call of a
draft in a session's buffer shows the draft, for the user to edit
\(see `drover-opencode--draft-result')."
  :type '(repeat string)
  :group 'drover)

(defvar drover-opencode--drafts-timer nil
  "The timer drawing again the calls that show drafts, or nil.")

(defvar drover-opencode--drafts-buffers nil
  "The buffers whose calls showing drafts are to be drawn again.")

(defvar drover-opencode--naming-draft-keys nil
  "Non-nil while text names the keys acting on a draft.
`substitute-command-keys' names a key only where it acts, and a key of
`drover-opencode-drafts-mode-map' acts on a draft alone: its filter,
`drover-opencode--draft-key', then answers as on a draft.")

(defun drover-opencode--draft-input-text (input)
  "Return the text INPUT, a call's, gives a draft, or nil."
  (let ((text (alist-get 'text input)))
    (and (stringp text) (not (string-blank-p text)) text)))

(defun drover-opencode--draft-call-origin (tool input)
  "Return the :origin of the draft a call of TOOL given INPUT made, or nil."
  (if (string-suffix-p "-plan-create" tool)
      (drover-drafts-terraform-origin (alist-get 'directory input) (alist-get 'host input))
    (when-let* ((text (drover-opencode--draft-input-text input)))
      (drover-drafts-origin text))))

(defun drover-opencode--draft-calls (session)
  "Return the calls of drafts in this buffer, in order, as (KEY CHILD NUMBER).
KEY and CHILD name a call as `opencode-tool-result-functions' gets it,
NUMBER the draft of SESSION it wrote, or nil when none is known.  Of the
calls that made drafts of one origin, the last made the last of those
drafts, and so on back: drover lets the oldest go."
  (let* ((key (drover-drafts--key session))
         (made (make-hash-table :test #'equal))
         (calls nil))
    (dolist (draft (plist-get (drover-drafts--list key) :drafts))
      (push (plist-get draft :id) (gethash (plist-get draft :origin) made)))
    (cl-flet ((add (key child tool input status)
                (when (and (member tool drover-opencode-drafts-tools) (equal status "completed"))
                  (push (list key child
                              (if (string-suffix-p "-update" tool)
                                  (let ((number (alist-get 'number input)))
                                    (cond ((natnump number) number)
                                          ((and (stringp number) (string-match "[0-9]+" number))
                                           (string-to-number (match-string 0 number)))))
                                (cons 'made (drover-opencode--draft-call-origin tool input))))
                        calls))))
      (dolist (overlay (sort (opencode-tool-blocks) :key #'overlay-start))
        (let ((data (opencode-block-data overlay)))
          (if (opencode-execute-container-p data)
              (seq-do-indexed
               (lambda (call index)
                 (add (plist-get data :key) index (opencode-execute-call-name (alist-get 'tool call))
                      (alist-get 'input call) (alist-get 'status call)))
               (opencode-execute-calls (plist-get data :metadata)))
            (add (plist-get data :key) nil (plist-get data :tool) (plist-get data :input)
                 (plist-get data :status))))))
    (dolist (call calls)
      (when (eq (car-safe (nth 2 call)) 'made)
        (let ((origin (cdr (nth 2 call))))
          (setf (nth 2 call) (and origin (pop (gethash origin made)))))))
    (nreverse calls)))

(defun drover-opencode--draft-of-call (session key child)
  "Return the number of SESSION's draft the call KEY, CHILD shows, or nil.
It shows the draft it wrote when it is the draft's last call in this
buffer."
  (let* ((calls (drover-opencode--draft-calls session))
         (number (nth 2 (seq-find (lambda (call) (and (equal (car call) key) (equal (nth 1 call) child)))
                                  calls))))
    (and number
         (equal (seq-take (car (last (seq-filter (lambda (call) (eql (nth 2 call) number)) calls))) 2)
                (list key child))
         number)))

(defun drover-opencode--draft-keys (string)
  "Return STRING with the keys acting on a draft it names, wherever point is.
As `substitute-command-keys' in `drover-opencode-drafts-mode-map', each
key in the face of keys in help, as Markdown leaves it."
  (let ((drover-opencode--naming-draft-keys t))
    (substitute-command-keys (concat "\\<drover-opencode-drafts-mode-map>" string))))

(defun drover-opencode--draft-status-line (draft)
  "Return the line of DRAFT telling where it stands and the keys acting on it."
  (if (drover-drafts-plan-p draft)
      (drover-opencode--plan-status-line draft)
    (drover-opencode--message-status-line draft)))

(defun drover-opencode--plan-status-line (draft)
  "Return the line of DRAFT, a plan, telling where it stands and its keys."
  (let ((outcome (plist-get draft :outcome)))
    (pcase (plist-get draft :status)
      ('draft (concat "_Waiting for you._ "
                      (drover-opencode--draft-keys
                       "\\[drover-drafts-send-now] applies · \\[drover-drafts-approve-toggle] approves for the agent to apply · \\[drover-drafts-edit] shows it apart · \\[drover-drafts-discard-at-point] discards")))
      ('approved (concat (if (eq (plist-get draft :approval) 'prompt) "_Approved by your prompt_" "_Approved_")
                         ": the agent applies this very plan.  "
                         (drover-opencode--draft-keys
                          "\\[drover-drafts-send-now] applies now · \\[drover-drafts-approve-toggle] withdraws the approval")))
      ('sending "_Being applied…_")
      ('sent (concat "_Applied:_ " (or (plist-get outcome :label) "")))
      ('failed "_Failed: this plan is applied no more._")
      ('discarded "_Discarded._"))))

(defun drover-opencode--message-status-line (draft)
  "Return the line of DRAFT, a message, telling where it stands and its keys."
  (let ((hint (drover-opencode--draft-keys
               (concat "\\[drover-drafts-send-now] sends · \\[drover-drafts-approve-toggle] approves for the agent to send · \\[drover-drafts-edit] edits apart · \\[drover-drafts-edit-recipients] changes where it goes · "
                       (if (plist-get draft :files) "\\[drover-drafts-remove-file-at-point] removes a file · " "")
                       "\\[drover-drafts-discard-at-point] discards"))))
    (pcase (plist-get draft :status)
      ('draft (concat "_Waiting for you._ " hint))
      ('approved (concat (if (eq (plist-get draft :approval) 'prompt)
                             "_Approved by your prompt_"
                           "_Approved_")
                         ": the agent sends it as it stands.  "
                         (drover-opencode--draft-keys
                          "\\[drover-drafts-send-now] sends now · \\[drover-drafts-approve-toggle] withdraws the approval")))
      ('sending "_Being sent…_")
      ('sent (concat "_Sent:_ " (or (plist-get (plist-get draft :outcome) :link)
                                    (plist-get (plist-get draft :outcome) :label) "")))
      ('discarded "_Discarded._"))))

(defun drover-opencode--draft-result (data)
  "Return the draft the call of DATA wrote, as drover holds it now, or nil.
For `opencode-tool-result-functions': the last call of a draft in the
buffer shows it, the others as any call.  The text of a draft still to
send is one the user edits in place, kept as drover's (see
`opencode-editable'); a draft of another host's session is that
host's, read from it when not yet."
  (when-let* ((session (drover-buffer-session (current-buffer)))
              ((require 'drover-drafts nil t))
              (key (drover-drafts--key session)))
    (when (and (drover-drafts--there-p key) (null (drover-drafts--list key))
               (featurep 'drover-remote) (require 'drover-remote-drafts nil t))
      (drover-remote-drafts-want key))
    (when-let* ((number (drover-opencode--draft-of-call session (plist-get data :key) (plist-get data :child)))
                (draft (drover-drafts-get key number)))
      (let ((buffer (current-buffer))
            (plan (drover-drafts-plan-p draft))
            (open (memq (plist-get draft :status) '(draft approved))))
        (concat (format "**%s** · %s · " (drover-drafts-name draft) (drover-drafts-kind-label (plist-get draft :kind)))
                (if plan (opencode-fontify-as (drover-drafts-to-text draft) 'verbatim) (drover-drafts-to-text draft))
                "\n\n"
                (when-let* ((variables (and plan (drover-drafts-variables-text draft))))
                  (concat (opencode-fontify-as (concat "With " variables) 'verbatim) "\n\n"))
                (when-let* ((lines (drover-drafts-file-lines draft)))
                  (concat (mapconcat (lambda (line) (opencode-fontify-as line 'verbatim)) lines "\n") "\n\n"))
                (cond
                 (plan
                  (opencode-fontify-as (concat (drover-drafts-terraform-fontify (plist-get draft :text)) "\n")
                                       'verbatim))
                 (open
                  (opencode-editable
                   (plist-get draft :text)
                   :id (list 'drover-draft key number)
                   :keymap drover-opencode-drafts-mode-map
                   :commit (lambda (text)
                             (drover-drafts-act key number "edit" (list :text text)
                                                (drover-drafts--report (format "Draft #%d not kept" number))))
                   :editing (lambda (on)
                              (drover-drafts-act key number "editing" (list :token (cons buffer number) :on on)
                                                 #'ignore))))
                 (t (opencode-fontify-as (concat (plist-get draft :text) "\n") 'verbatim)))
                (and (plist-get draft :error)
                     (if plan
                         (concat "\n" (opencode-fontify-as (plist-get draft :error) 'verbatim) "\n")
                       (format "\n_Did not go: %s_\n" (plist-get draft :error))))
                "\n" (drover-opencode--draft-status-line draft))))))

(defun drover-opencode--draft-summary (input)
  "Return the description of a call writing a draft given INPUT."
  (let ((text (drover-opencode--draft-input-text input))
        (number (alist-get 'number input)))
    (string-join (delq nil (list (and number (format "#%s" number))
                                 (alist-get 'kind input)
                                 (when-let* ((directory (alist-get 'directory input)))
                                   (let ((host (alist-get 'host input)))
                                     (concat (and (stringp host) (not (string-blank-p host)) (concat host ":"))
                                             (format "%s" directory))))
                                 (and text (drover-bound-line (replace-regexp-in-string "\n+" " " text) 80))))
                 " ")))

(defun drover-opencode--draft-at (position)
  "Return the draft whose call shows at POSITION in this buffer, or nil.
As (SESSION . NUMBER)."
  (when-let* ((block (opencode-block-at position))
              (data (opencode-block-data block))
              ((member (plist-get data :tool) drover-opencode-drafts-tools))
              (session (drover-buffer-session (current-buffer)))
              ((require 'drover-drafts nil t))
              (number (drover-opencode--draft-of-call
                       session (plist-get data :key)
                       (and (overlay-get block 'opencode-parent) (plist-get data :child)))))
    (cons session number)))

(defun drover-opencode--draft-at-point ()
  "Return the draft at point, as (SESSION . NUMBER), or nil.
The value of `drover-drafts-at-point-function' in a session's buffer."
  (drover-opencode--draft-at (point)))

(defun drover-opencode--draft-key (command)
  "Return COMMAND on a draft a call shows, else nil.
The filter of the keys of `drover-opencode-drafts-mode-map'; COMMAND
too while text names those keys (`drover-opencode--naming-draft-keys')."
  (and (or drover-opencode--naming-draft-keys (drover-opencode--draft-at (point))) command))

(defvar-keymap drover-opencode-drafts-mode-map
  :doc "Keys of the drafts the calls of a session's buffer show.
Each is bound through `drover-opencode--draft-key': a key of this map
on a draft alone."
  "C-c C-c" '(menu-item "" drover-drafts-send-now :filter drover-opencode--draft-key)
  "C-c C-a" '(menu-item "" drover-drafts-approve-toggle :filter drover-opencode--draft-key)
  "C-c '" '(menu-item "" drover-drafts-edit :filter drover-opencode--draft-key)
  "C-c C-k" '(menu-item "" drover-drafts-discard-at-point :filter drover-opencode--draft-key)
  "C-c C-d" '(menu-item "" drover-drafts-remove-file-at-point :filter drover-opencode--draft-key)
  "C-c C-t" '(menu-item "" drover-drafts-edit-recipients :filter drover-opencode--draft-key))

(define-minor-mode drover-opencode-drafts-mode
  "Keys on the drafts the calls of an OpenCode buffer show.
\\<drover-opencode-drafts-mode-map>
On a draft:
\\[drover-drafts-send-now] sends it now, or applies a plan.
\\[drover-drafts-approve-toggle] approves it for its agent to send, or withdraws that.
\\[drover-drafts-edit] edits it in a buffer of its own, where a plan shows whole.
\\[drover-drafts-remove-file-at-point] removes the file of the line at point, or one asked for.
\\[drover-drafts-edit-recipients] changes where it goes.
\\[drover-drafts-discard-at-point] discards it.
Its text is edited in place.  Anywhere else, these keys are what they
are without the mode."
  :lighter nil
  :interactive nil
  (if drover-opencode-drafts-mode
      (setq-local drover-drafts-at-point-function #'drover-opencode--draft-at-point)
    (when (eq drover-drafts-at-point-function #'drover-opencode--draft-at-point)
      (kill-local-variable 'drover-drafts-at-point-function))))

(defun drover-opencode--drafts-redraw ()
  "Draw again the calls that show drafts, in the buffers waiting for it."
  (drover-with-reporting "OpenCode drafts"
    (setq drover-opencode--drafts-timer nil)
    (let ((buffers drover-opencode--drafts-buffers))
      (setq drover-opencode--drafts-buffers nil)
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (dolist (overlay (opencode-tool-blocks))
              (when (opencode-block-calls-p (opencode-block-data overlay) drover-opencode-drafts-tools)
                (opencode-refresh-block overlay)))))))))

(defun drover-opencode--drafts-redraw-soon (buffer)
  "Draw again the calls of BUFFER that show drafts, a moment later."
  (cl-pushnew buffer drover-opencode--drafts-buffers)
  (unless (timerp drover-opencode--drafts-timer)
    (setq drover-opencode--drafts-timer (run-at-time 0.1 nil #'drover-opencode--drafts-redraw))))

(defun drover-opencode--drafts-changed (key _number)
  "Draw again the drafts of KEY where an OpenCode buffer shows them.
On `drover-drafts-changed-hook'."
  (drover-with-reporting "OpenCode drafts"
    (when (boundp 'opencode-tool-result-functions)
      (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
        (when-let* ((session (drover-buffer-session buffer))
                    ((equal (drover-drafts--key session) key)))
          (drover-opencode--drafts-redraw-soon buffer))))))

(defun drover-opencode--drafts-before-send (key number)
  "Keep the user's edits of the draft NUMBER of KEY in the buffers showing it.
On `drover-drafts-before-send-functions'."
  (when (fboundp 'opencode-editable-find)
    (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
      (with-current-buffer buffer
        (when-let* ((overlay (opencode-editable-find (list 'drover-draft key number)))
                    ((opencode-editable-dirty-p overlay)))
          (opencode-editable-commit overlay))))))

(defun drover-opencode--drafts-block-finished (overlay)
  "Draw the calls showing drafts again when block OVERLAY, finished, wrote one."
  (drover-with-reporting "OpenCode drafts"
    (when (opencode-block-calls-p (opencode-block-data overlay) drover-opencode-drafts-tools)
      (drover-opencode--drafts-redraw-soon (overlay-buffer overlay)))))

(defun drover-opencode--drafts-replayed ()
  "Draw the calls showing drafts again in this buffer, its transcript written."
  (drover-with-reporting "OpenCode drafts"
    (drover-opencode--drafts-redraw-soon (current-buffer))))

(defun drover-opencode--drafts-install ()
  "Have the calls writing drafts show them in OpenCode buffers, to edit in place.
Where opencode.el lets a result hold text the user edits (see
`opencode-editable'); an older one shows the calls as any other."
  (when (fboundp 'opencode-editable)
    (dolist (tool drover-opencode-drafts-tools)
      (setf (alist-get tool opencode-tool-result-functions nil nil #'equal)
            #'drover-opencode--draft-result)
      (unless (alist-get tool opencode-tool-summary-functions nil nil #'equal)
        (setf (alist-get tool opencode-tool-summary-functions nil nil #'equal)
              #'drover-opencode--draft-summary)))
    (add-hook 'drover-drafts-changed-hook #'drover-opencode--drafts-changed)
    (add-hook 'drover-drafts-before-send-functions #'drover-opencode--drafts-before-send)
    (add-hook 'opencode-session-replayed-hook #'drover-opencode--drafts-replayed)
    (add-hook 'opencode-blocks-finished-functions #'drover-opencode--drafts-block-finished)
    (add-hook 'opencode-session-mode-hook #'drover-opencode-drafts-mode)
    (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
      (with-current-buffer buffer
        (drover-opencode-drafts-mode 1)))))

(defun drover-opencode--drafts-uninstall ()
  "Undo `drover-opencode--drafts-install'."
  (when (boundp 'opencode-tool-result-functions)
    (setopt opencode-tool-result-functions
            (seq-remove (lambda (entry) (eq (cdr entry) #'drover-opencode--draft-result))
                        opencode-tool-result-functions))
    (setopt opencode-tool-summary-functions
            (seq-remove (lambda (entry) (eq (cdr entry) #'drover-opencode--draft-summary))
                        opencode-tool-summary-functions)))
  (remove-hook 'drover-drafts-changed-hook #'drover-opencode--drafts-changed)
  (remove-hook 'drover-drafts-before-send-functions #'drover-opencode--drafts-before-send)
  (remove-hook 'opencode-session-replayed-hook #'drover-opencode--drafts-replayed)
  (remove-hook 'opencode-blocks-finished-functions #'drover-opencode--drafts-block-finished)
  (remove-hook 'opencode-session-mode-hook #'drover-opencode-drafts-mode)
  (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
    (with-current-buffer buffer
      (drover-opencode-drafts-mode -1)))
  (when (timerp drover-opencode--drafts-timer)
    (cancel-timer drover-opencode--drafts-timer))
  (setq drover-opencode--drafts-timer nil
        drover-opencode--drafts-buffers nil))

;;;; Installing

(defun drover-opencode--buffers (mode)
  "Return the live buffers whose major mode derives from MODE."
  (match-buffers `(derived-mode . ,mode)))

(defun drover-opencode--install ()
  "Fit opencode.el's session buffers, existing and future, into drover's keys.
RET in their transcripts quotes in drover's prompt, and their withdrawn
prompts are edited there, unless the user chose functions of their own
\(see `drover-opencode-quote-old-input')."
  (add-hook 'opencode-session-mode-hook #'drover-opencode--setup-session-buffer)
  (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
    (with-current-buffer buffer
      (drover-opencode--setup-session-buffer)))
  ;; A user's own function stays.
  (unless opencode-command-keys-function
    (setq opencode-command-keys-function #'drover-opencode--command-keys))
  ;; Earlier versions edited the whole prompt on RET.
  (when (memq (bound-and-true-p opencode-old-input-function) '(nil drover-opencode-edit-old-input))
    (setq opencode-old-input-function #'drover-opencode-quote-old-input))
  (unless (bound-and-true-p opencode-withdrawn-prompt-function)
    (setq opencode-withdrawn-prompt-function #'drover-opencode-edit-withdrawn))
  (when (and (boundp 'opencode-session-summary-function) (null opencode-session-summary-function))
    (setq opencode-session-summary-function #'drover-opencode-brief)
    (drover-opencode--show-briefs))
  ;; Here rather than as the backend starts: a drover loaded anew follows them at once.
  (opencode-events-register "session.inbox.enqueued" #'drover-opencode--prompt-enqueued)
  (opencode-events-register "server.connected" #'drover-opencode--prompts-missed)
  (drover-opencode--items-install)
  (drover-opencode--drafts-install))

(defun drover-opencode--uninstall ()
  "Undo `drover-opencode--install'."
  (opencode-events-unregister "session.inbox.enqueued" #'drover-opencode--prompt-enqueued)
  (opencode-events-unregister "server.connected" #'drover-opencode--prompts-missed)
  (drover-opencode--items-uninstall)
  (drover-opencode--drafts-uninstall)
  (remove-hook 'opencode-session-mode-hook #'drover-opencode--setup-session-buffer)
  (dolist (buffer (drover-opencode--buffers 'opencode-session-mode))
    (with-current-buffer buffer
      (drover-opencode--teardown-session-buffer)))
  (when (eq opencode-command-keys-function #'drover-opencode--command-keys)
    (setq opencode-command-keys-function nil))
  (when (eq (bound-and-true-p opencode-old-input-function) #'drover-opencode-quote-old-input)
    (setq opencode-old-input-function nil))
  (when (eq (bound-and-true-p opencode-withdrawn-prompt-function) #'drover-opencode-edit-withdrawn)
    (setq opencode-withdrawn-prompt-function nil))
  (when (eq (bound-and-true-p opencode-session-summary-function) #'drover-opencode-brief)
    (setq opencode-session-summary-function nil)
    (drover-opencode--show-briefs)))

(drover-opencode--install)

(defun drover-opencode-unload-function ()
  "Forget the `opencode' backend and stop following opencode.el.
OpenCode buffers lose drover's keys."
  (remove-hook 'opencode-state-updated-functions #'drover-opencode--updated)
  (remove-hook 'opencode-session-buffer-functions #'drover-opencode--updated)
  (remove-hook 'opencode-catalog-changed-functions #'drover-opencode--catalog-changed)
  (remove-hook 'opencode-handed-back-functions #'drover-opencode--handed-back)
  (remove-hook 'opencode-input-sent-functions #'drover-opencode--input-sent)
  (opencode-events-unregister "project.updated" #'drover-opencode--projects-changed)
  (opencode-events-unregister "server.connected" #'drover-opencode--projects-changed)
  (dolist (type drover-opencode--moving-events)
    (opencode-events-unregister type #'drover-opencode--sessions-moved))
  (opencode-events-unregister "session.deleted" #'drover-opencode--session-deleted)
  (when (timerp drover-opencode--refetch-timer)
    (cancel-timer drover-opencode--refetch-timer))
  (drover-opencode--uninstall)
  (drover-unregister-backend 'opencode)
  (drover-unregister-resumer 'opencode 'opencode)
  (drover-opencode--unregister-engine)
  nil)

(provide 'drover-opencode)
;;; drover-opencode.el ends here
