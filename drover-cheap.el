;;; drover-cheap.el --- The cheap model of this host's OpenCode catalog  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, llm, convenience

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

;; `drover-model-cheap' tells the model small requests of this host
;; should run, such as the summaries of `drover-summary', and the
;; models to try after it: the cheap models the providers of this
;; host's OpenCode service offer, as the user prefers them, chosen from
;; the service's catalogs alone.  `drover-cheap-generate' has them
;; write what a prompt asks, trying the next when one is unavailable,
;; and waiting for a model the service is still loading.  A request
;; someone waits for, such as a description in a prompt for the user,
;; is quick: its chain tries the quickest tiers first
;; (`drover-cheap-quick-tiers'), at the least effort they offer
;; (`drover-cheap-quick-variant').
;;
;; Programs outside Emacs ask through emacsclient:
;; `drover-cheap-external-generate' takes a request a program left in a
;; directory of its own and returns at once, the answer written there
;; once the model answered.  The program etc/drover-cheap.mjs does that
;; for any program: a prompt on its standard input, the answer on its
;; standard output.
;;
;; Every model of a tier of `drover-cheap-families' a usable provider
;; offers is ranked.  A model is current when its version, read from
;; its identifier (`drover-cheap-versions'), is the newest the usable
;; providers offer of its family, outdated otherwise: outdated models
;; come after every current one.  Then come providers in the order of
;; the classes this kind of host uses (`drover-cheap-host-kind',
;; `drover-cheap-provider-orders'), a provider belonging to the first
;; class of that order it matches (`drover-cheap-provider-classes'):
;; by its identifier, or by how the service is signed in to it, a
;; subscription, a key, or a plugin's own credentials.  Then the tier,
;; then, within a tier, the newer version and the model released last,
;; the edition not premium and the cheaper.  The chain tried is the
;; best model of each provider, in that order, since what makes a model
;; unavailable, a quota, a login, an outage, is mostly its provider's.
;;
;; A provider the service is not signed in to, one excluded
;; (`drover-cheap-excluded-providers'), a provider disabled, a model
;; excluded (`drover-cheap-excluded-models', spot capacity by default)
;; and a model disabled or deprecated are never chosen.
;;
;; The resolution is kept until a catalog changes; how the service is
;; signed in to each provider comes from its integrations
;; (/api/integration), read again as they change.  Each host resolves
;; its own: its catalogs, and its kind, which its configuration sets.
;;
;; `drover-cheap-title-mode' has the local OpenCode service title its
;; sessions with the cheap model, naming it for the title agent in a
;; configuration file of the service's own (`drover-cheap-title-file').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'drover-core)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 18))
  (load "drover-core" nil t))

(declare-function opencode-call-with-service "opencode-common" (service function &rest arguments))
(declare-function opencode-service-remote-p "opencode-common" (&optional service))
(declare-function opencode-normalize-directory "opencode-common" (directory))
(declare-function opencode-catalog "opencode-session" (kind &optional directory))
(declare-function opencode-catalog-cached-p "opencode-session" (kind &optional directory))
(declare-function opencode-catalog-fetch "opencode-session" (kind callback &optional directory else))
(declare-function opencode-events-register "opencode-events" (type function))
(declare-function opencode-events-unregister "opencode-events" (type function))
(declare-function opencode-request "opencode-http" (method path &rest arguments))
(declare-function opencode-request-data "opencode-http" (response))
(declare-function opencode-error-data "opencode-http" (error))
(declare-function opencode-error-describe "opencode-http" (error))
(declare-function opencode-error-status "opencode-http" (error))
(declare-function opencode-error-tag "opencode-http" (error))
(declare-function opencode-service-read-registration "opencode-service" ())
(defvar opencode-catalog-generation)

(defgroup drover-cheap nil
  "The cheap model of this host, for small requests such as summaries."
  :group 'drover
  :prefix "drover-cheap-")

;;;; Options

(defcustom drover-cheap-host-kind 'personal
  "The kind of this host, choosing the providers it may use and their order.
A key of `drover-cheap-provider-orders': `mongodb' for a host of
MongoDB's, which uses MongoDB's AI providers alone, `personal' for one
of the user's own, which prefers what costs least, `aiur' for a host of
the homelab, whose models all go through its LiteLLM proxy, by the
aliases it serves per job, such as agent-cheap.  Set it per host, in
its configuration: it is not guessed."
  :type '(choice (const :tag "A MongoDB host: MongoDB's AI providers alone" mongodb)
                 (const :tag "A personal host: subscriptions, MongoDB's AI, then APIs" personal)
                 (const :tag "A homelab host: the LiteLLM proxy's aliases alone" aiur)
                 (symbol :tag "Another key of `drover-cheap-provider-orders'"))
  :group 'drover-cheap)

(defcustom drover-cheap-provider-classes
  '((github-copilot :id "\\`github-copilot\\'")
    (grove-bedrock :id "\\`ai-gateway-\\(?:anthropic\\|openai\\|misc\\)\\'")
    (fireworks :id "\\`fireworks-ai\\'")
    (prodsec :id "\\`prodsec-gateway\\'")
    (mongodb-ai :id "\\`\\(?:ai-gateway-\\(?:anthropic\\|openai\\|misc\\)\\|prodsec-gateway\\)\\'")
    (litellm :id "\\`litellm\\'")
    (subscription :auth (subscription))
    (api :auth (api plugin)))
  "Classes of providers, which `drover-cheap-provider-orders' orders.
Each entry is (CLASS . CONDITIONS), CONDITIONS a plist of:

 :id    A regexp the provider's identifier matches.
 :auth  The ways the service may be signed in to it, a list of
        `subscription', a login to a subscription such as ChatGPT's,
        Claude's or Copilot's, `api', a key the service holds, and
        `plugin', a provider a plugin or the configuration defines,
        without an integration of the service, its credentials its own.

A provider is of CLASS when it meets every condition given.  The
defaults name MongoDB's providers, as the Grove plugin and the
MongoDB relay name them: the Grove gateway's providers by wire format
\(`grove-bedrock'), Fireworks, the ProdSec gateway, and the Grove
gateway's and the ProdSec gateway's as the relay serves them to
another host (`mongodb-ai'), and the homelab's LiteLLM proxy, as the
OpenCode configuration of a homelab host names it (`litellm')."
  :type '(alist :key-type (symbol :tag "Class")
                :value-type (plist :options ((:id regexp)
                                             (:auth (repeat (choice (const subscription) (const api)
                                                                    (const plugin)))))))
  :group 'drover-cheap)

(defcustom drover-cheap-provider-orders
  '((mongodb github-copilot grove-bedrock fireworks prodsec)
    (personal subscription mongodb-ai api)
    (aiur litellm))
  "The classes of providers each kind of host uses, in its order of preference.
Each entry is (KIND . CLASSES), KIND a value of
`drover-cheap-host-kind', CLASSES keys of `drover-cheap-provider-classes'.
A provider belongs to the first of CLASSES it is of; one of none is
not used.  Among current models (see `drover-cheap-versions'), those
of the first class come first, the best its providers offer (see
`drover-cheap-families'), then those of the next."
  :type '(alist :key-type (symbol :tag "Kind of host") :value-type (repeat (symbol :tag "Class")))
  :group 'drover-cheap)

(defcustom drover-cheap-excluded-providers '("\\`secateur-gateway-")
  "Regexps of the identifiers of providers never chosen.
The defaults exclude the copies of the Grove gateway's providers billed
to Secateur, which a session chooses explicitly."
  :type '(repeat regexp)
  :group 'drover-cheap)

(defcustom drover-cheap-families
  '((alias :id "\\`agent-cheap\\'")
    (haiku :family "\\`claude-haiku\\'" :id "claude-haiku")
    (luna :family "\\`gpt-luna\\'" :id "\\`gpt-[0-9.]+-luna\\(?:-\\|\\'\\)")
    (open-weight :family "\\`\\(?:deepseek\\|glm\\)-flash\\'" :id "\\(?:deepseek\\|glm\\)[-0-9a-z.]*-flash"))
  "Tiers of cheap models, best first.
Each entry is (TIER :family REGEXP :id REGEXP): a model is of TIER when
the family the catalog gives it matches :family, or, for a model of no
family, when its identifier matches :id, both downcased.  A tier may
take several families, as `open-weight' takes DeepSeek's and GLM's
flash models.  Within a tier, the newer version of a family comes
first, then the model released last.  The defaults are the alias a
LiteLLM proxy serves for cheap jobs, agent-cheap, which names no
family, then Anthropic's Haiku, OpenAI's Luna, then the flash models of
DeepSeek and GLM.  A
tier ranks models of the same currency and class of provider: see
`drover-cheap-versions' and `drover-cheap-provider-orders'."
  :type '(alist :key-type (symbol :tag "Tier")
                :value-type (plist :options ((:family regexp) (:id regexp))))
  :group 'drover-cheap)

(defcustom drover-cheap-versions
  '(("claude-haiku" . "claude-haiku-\\([0-9]+\\)\\(?:[.-]\\([0-9]\\{1,2\\}\\)\\)?\\(?:[^0-9]\\|\\'\\)\\|claude-\\([0-9]+\\)\\(?:[.-]\\([0-9]\\{1,2\\}\\)\\)?-haiku")
    ("gpt-luna" . "gpt-\\([0-9]+\\)\\(?:\\.\\([0-9]+\\)\\)?-luna")
    ("deepseek-flash" . "deepseek-v\\([0-9]+\\)\\(?:[.p]\\([0-9]+\\)\\)?\\(?:[^0-9]\\|\\'\\)")
    ("glm-flash" . "glm-\\([0-9]+\\)\\(?:[.p]\\([0-9]+\\)\\)?\\(?:[^0-9]\\|\\'\\)"))
  "How the identifier of a model of each family tells its version.
Each entry is (FAMILY . REGEXP), FAMILY a family as catalogs name them,
REGEXP matched against the last part of a model's identifier, after
its last slash, downcased: the numbers its groups match, in order, are
the version, compared as `version-list-<' does, such as 5.5 for
claude-haiku-5-5 and claude-haiku-5.5-20261007, 4.1 for
deepseek-v4p1-flash-1017.  A model of no family is of the first FAMILY
whose REGEXP its identifier matches.

The current version of a family is the newest the usable providers of
this host offer, whatever the dates catalogs tell, which differ from
one provider to another, or are missing: its models are current, those
of an older version outdated, and so is one whose identifier tells no
version, such as a router to the latest, when another tells one.
Outdated models come after every current one, whatever their provider."
  :type '(alist :key-type (string :tag "Family") :value-type regexp)
  :group 'drover-cheap)

(defcustom drover-cheap-premium-regexp "-\\(?:fast\\|ultrafast\\|priority\\)\\'"
  "Regexp of the identifiers of a model's premium editions, or nil.
Such as gpt-6-luna-fast beside gpt-6-luna: of two models released the
same day, the premium edition comes after."
  :type '(choice (const :tag "None" nil) regexp)
  :group 'drover-cheap)

(defcustom drover-cheap-excluded-models '("-spot\\(?:-\\|\\'\\)")
  "Regexps of the identifiers of models never chosen, downcased.
The defaults exclude the editions run on spot capacity, such as
Fireworks' deepseek-v4p1-flash-1017-spot, which the provider may take
back at any time."
  :type '(repeat regexp)
  :group 'drover-cheap)

(defcustom drover-cheap-attempts 4
  "How many models `drover-cheap-generate' asks at most, one after another.
The next is asked only when one was unavailable (see
`drover-cheap-fallback-p')."
  :type 'natnum
  :group 'drover-cheap)

(defcustom drover-cheap-variant "low"
  "Variant `drover-cheap-generate' runs a model at, when it offers it, or nil.
Such as low, the least effort Haiku offers.  A list of names is
taken in order, the first the model offers.  A model offering none
runs its default."
  :type '(choice (const :tag "The model's default" nil) string (repeat :tag "The first offered" string))
  :group 'drover-cheap)

(defcustom drover-cheap-quick-tiers '(alias luna)
  "Tiers of `drover-cheap-families' tried first for a request someone waits for.
Such as the description of a script in a prompt waiting for the
user, which `drover-cheap-generate' asks with QUICK: these tiers come
first, in this order, the others after them in theirs, and the
providers stay in the order of the host's kind.  On 2026-12-13 Copilot's
gpt-6-luna described a script at none in 0.5 to 0.75 s, its
claude-haiku-5.5 at low in 1 to 6 s, mostly 2 to 2.7, on both hosts."
  :type '(repeat (symbol :tag "Tier"))
  :group 'drover-cheap)

(defcustom drover-cheap-quick-variant '("none" "minimal" "low")
  "Variant a request someone waits for runs a model at, as `drover-cheap-variant'.
A name, a list of names, the first the model offers, or nil for its
default.  The least effort first: no reasoning, for a model that
offers it."
  :type '(choice (const :tag "The model's default" nil) string (repeat :tag "The first offered" string))
  :group 'drover-cheap)

(defcustom drover-cheap-quick-hedge 0.5
  "Seconds a request someone waits for gives a model before asking the next too.
The next of the chain is then asked as well, and the first answer
wins, so that a slow provider costs that long at most rather than its
whole timeout; nil asks the next only once a model failed.  On
2026-12-13 Copilot's gpt-6-luna described a script at none in 0.5 to
1 s, ChatGPT's, first on a personal host signed in to both, in 1 to
19 s; asking the next after 0.5 s answered in 1 to 1.7 s there, after
0.75 s in 1.3 to 1.6, after none in 1.2 to 3.9."
  :type '(choice (const :tag "Only once a model failed" nil) number)
  :group 'drover-cheap)

(defcustom drover-cheap-request-timeout 60
  "Seconds `drover-cheap-generate' waits for a model's answer."
  :type 'number
  :group 'drover-cheap)

(defcustom drover-cheap-load-wait 5
  "Seconds `drover-cheap-generate' waits for a model the service is loading.
OpenCode's stateless generation runs in the location of the service's
global configuration directory, which the service unloads once idle.
Asked while it loads again, the service knows no model of the plugins
not loaded yet, such as the built-in one listing Copilot's: a model it
does not know is then waited for that long at most, and asked again once
listed (see `drover-cheap--await-model')."
  :type 'number
  :group 'drover-cheap)

(defcustom drover-cheap-timeout 10
  "Seconds `drover-model-cheap' waits for the catalogs, called interactively."
  :type 'number
  :group 'drover-cheap)

(defcustom drover-cheap-title-file nil
  "File where `drover-cheap-title-mode' names the model of OpenCode's titles.
Nil for opencode.json in the global configuration directory of this
host's OpenCode service, as the service finds it: $OPENCODE_CONFIG_DIR,
else opencode under $XDG_CONFIG_HOME or ~/.config.  The service reads
that file with opencode.jsonc, whose settings win, and reloads it as it
changes.  The mode writes the file, and deletes it, only while it holds
nothing but what the mode writes."
  :type '(choice (const :tag "The service's global opencode.json" nil) file)
  :group 'drover-cheap)

;;;; How the service is signed in to providers

(defun drover-cheap-integration-auths (integrations)
  "Return how the service is signed in to each of INTEGRATIONS, an alist.
INTEGRATIONS are the data of /api/integration; the alist maps the
identifier of each integration connected to `subscription', for a
login (OAuth), or `api', for a key or the environment."
  (let ((auths nil))
    (dolist (integration (and (listp integrations) integrations))
      (let ((id (and (consp integration) (alist-get 'id integration)))
            (connections (and (consp integration) (alist-get 'connections integration))))
        (when (and (stringp id) (consp connections))
          (push (cons id (if (seq-some (lambda (connection)
                                         (and (consp connection)
                                              (equal (alist-get 'method connection) "oauth")))
                                       connections)
                             'subscription
                           'api))
                auths))))
    (nreverse auths)))

(defun drover-cheap-provider-auth (provider auths)
  "Return how the service is signed in to PROVIDER, of its catalog, or nil.
AUTHS is the alist of `drover-cheap-integration-auths', or `unknown'
for a service telling no integrations.  It is `subscription' or `api'
as the provider's integration is connected; `api' for a key its
settings hold; `plugin' for a provider of no integration, which a
plugin or the configuration defines; nil for an integration not
connected, which the service cannot use.  With AUTHS `unknown', a
provider of an integration counts as `api'."
  (let* ((integration (alist-get 'integrationID provider))
         (auth (and (stringp integration) (listp auths)
                    (alist-get integration auths nil nil #'equal))))
    (cond
     (auth auth)
     ((alist-get 'apiKey (alist-get 'settings provider)) 'api)
     ((not (stringp integration)) 'plugin)
     ((eq auths 'unknown) 'api))))

(defun drover-cheap--excluded-p (provider-id)
  "Return non-nil when PROVIDER-ID is never chosen."
  (seq-some (lambda (regexp) (string-match-p regexp provider-id)) drover-cheap-excluded-providers))

(defun drover-cheap--class-p (conditions provider-id auth)
  "Return non-nil when PROVIDER-ID, signed in as AUTH, meets CONDITIONS."
  (let ((id (plist-get conditions :id))
        (auths (plist-get conditions :auth)))
    (and (or id auths)
         (or (null id) (string-match-p id provider-id))
         (or (null auths) (memq auth auths)))))

(defun drover-cheap--order (&optional kind)
  "Return the classes of providers hosts of KIND use, by default this one's."
  (cdr (assq (or kind drover-cheap-host-kind) drover-cheap-provider-orders)))

(defun drover-cheap-provider-class (provider-id auth &optional kind)
  "Return the class of the provider PROVIDER-ID, signed in as AUTH, or nil.
It is the first class of the order of hosts of KIND, by default this
one's, that the provider is of (see `drover-cheap-provider-orders');
nil for a provider excluded, not signed in, or of no class of that
order, which is not used."
  (and (stringp provider-id) auth
       (not (drover-cheap--excluded-p provider-id))
       (seq-find (lambda (class)
                   (drover-cheap--class-p (cdr (assq class drover-cheap-provider-classes)) provider-id auth))
                 (drover-cheap--order kind))))

;;;; Choosing the model

(defun drover-cheap--tier (model)
  "Return the index of the tier of MODEL, of the model catalog, or nil."
  (let ((family (alist-get 'family model))
        (id (alist-get 'id model))
        (case-fold-search t))
    (cl-position-if (lambda (tier)
                      (let ((family-regexp (plist-get (cdr tier) :family))
                            (id-regexp (plist-get (cdr tier) :id)))
                        (if (and (stringp family) (not (string-empty-p family)))
                            (and family-regexp (string-match-p family-regexp (downcase family)))
                          (and id-regexp (stringp id) (string-match-p id-regexp (downcase id))))))
                    drover-cheap-families)))

(defun drover-cheap--excluded-model-p (id)
  "Return non-nil when the model ID is never chosen.
See `drover-cheap-excluded-models'."
  (let ((id (downcase id)))
    (seq-some (lambda (regexp) (string-match-p regexp id)) drover-cheap-excluded-models)))

(defun drover-cheap--usable-p (model)
  "Return non-nil when MODEL, an entry of the model catalog, may be chosen.
Neither disabled, deprecated nor excluded."
  (and (stringp (alist-get 'id model))
       (stringp (alist-get 'providerID model))
       (not (memq (alist-get 'enabled model t) '(nil :false)))
       (not (equal (alist-get 'status model) "deprecated"))
       (not (drover-cheap--excluded-model-p (alist-get 'id model)))))

(defun drover-cheap--released (model)
  "Return when MODEL was released, in milliseconds, 0 when unknown."
  (let ((released (alist-get 'released (alist-get 'time model))))
    (if (numberp released) released 0)))

(defun drover-cheap--cost (model)
  "Return what a million tokens MODEL reads cost, 0 when unknown.
A subscription's models tell no cost."
  (let* ((cost (alist-get 'cost model))
         (first (if (and (consp cost) (consp (car cost)) (consp (caar cost))) (car cost) cost))
         (input (and (consp first) (alist-get 'input first))))
    (if (numberp input) input 0)))

(defun drover-cheap--premium-p (model)
  "Return non-nil when MODEL is a premium edition.
See `drover-cheap-premium-regexp'."
  (and drover-cheap-premium-regexp
       (string-match-p drover-cheap-premium-regexp (alist-get 'id model))))

(defun drover-cheap--base-name (model)
  "Return the identifier of MODEL after its last slash, downcased."
  (car (last (split-string (downcase (alist-get 'id model)) "/"))))

(defun drover-cheap--family (model)
  "Return the family of MODEL, downcased, or nil.
The family the catalog gives it, else the first of
`drover-cheap-versions' its identifier matches."
  (let ((family (alist-get 'family model)))
    (if (and (stringp family) (not (string-empty-p family)))
        (downcase family)
      (let ((name (drover-cheap--base-name model)))
        (car (seq-find (lambda (entry) (string-match-p (cdr entry) name)) drover-cheap-versions))))))

(defun drover-cheap--version (model family)
  "Return the version of MODEL, of FAMILY, a list of numbers, or nil.
Its identifier tells it, as `drover-cheap-versions' reads it."
  (when-let* ((regexp (cdr (assoc family drover-cheap-versions)))
              (name (drover-cheap--base-name model))
              ((string-match regexp name)))
    (let ((version nil))
      (dotimes (group (/ (length (match-data)) 2))
        (when-let* (((> group 0))
                     (number (match-string group name)))
          (push (string-to-number number) version)))
      (nreverse version))))

(defun drover-cheap--newer-p (a b)
  "Return non-nil when version A is newer than version B, either nil."
  (and a (or (null b) (version-list-< b a))))

(defun drover-cheap--better-p (a b)
  "Return non-nil when candidate A comes before candidate B.
Each is a plist of `drover-cheap--candidates'.  The current before the
outdated, then the provider of the class first in the host's order,
then the better tier, then the newer version of a family, then the
model released last, then the edition not premium, then the cheaper,
then the provider listed first, then the shorter identifier, then the
first in order."
  (let ((ma (plist-get a :model)) (mb (plist-get b :model)))
    (cl-flet ((differ (key) (not (equal (plist-get a key) (plist-get b key)))))
      (cond
       ((differ :outdated) (not (plist-get a :outdated)))
       ((differ :rank) (< (plist-get a :rank) (plist-get b :rank)))
       ((differ :tier) (< (plist-get a :tier) (plist-get b :tier)))
       ((and (equal (plist-get a :family) (plist-get b :family))
             (not (version-list-= (or (plist-get a :version) '(-1)) (or (plist-get b :version) '(-1)))))
        (drover-cheap--newer-p (plist-get a :version) (plist-get b :version)))
       ((differ :released) (> (plist-get a :released) (plist-get b :released)))
       ((not (eq (not (drover-cheap--premium-p ma)) (not (drover-cheap--premium-p mb))))
        (not (drover-cheap--premium-p ma)))
       ((/= (drover-cheap--cost ma) (drover-cheap--cost mb))
        (< (drover-cheap--cost ma) (drover-cheap--cost mb)))
       ((differ :position) (< (plist-get a :position) (plist-get b :position)))
       ((/= (length (alist-get 'id ma)) (length (alist-get 'id mb)))
        (< (length (alist-get 'id ma)) (length (alist-get 'id mb))))
       (t (string< (alist-get 'id ma) (alist-get 'id mb)))))))

(defun drover-cheap--release-dates (models)
  "Return when each model of MODELS was released, by name, a table.
A provider may list a model without its date, which another lists
with it: the table maps the downcased name of every model dated to its
latest date, in milliseconds."
  (let ((dates (make-hash-table :test #'equal)))
    (dolist (model models)
      (when-let* (((consp model))
                   (name (alist-get 'name model))
                   ((stringp name))
                   (released (drover-cheap--released model))
                   ((> released 0)))
        (puthash (downcase name) (max released (gethash (downcase name) dates 0)) dates)))
    dates))

(defun drover-cheap--released-of (model dates)
  "Return when MODEL was released, its own date, else that DATES give its name.
0 when neither tells.  DATES is a table of `drover-cheap--release-dates'."
  (let ((released (drover-cheap--released model))
        (name (alist-get 'name model)))
    (if (or (> released 0) (not (stringp name)))
        released
      (gethash (downcase name) dates 0))))

(defun drover-cheap--candidates (models providers auths kind)
  "Return the models of MODELS a host of KIND may choose, as plists.
PROVIDERS and AUTHS are as `drover-cheap-rank' takes them.  Each is
\(:model MODEL :provider PROVIDER :class CLASS :rank RANK :auth AUTH
:tier TIER :position POSITION :released RELEASED :family FAMILY
:version VERSION :outdated OUTDATED): the catalog's entries of the
model and of its provider, the class of the provider and its index in
KIND's order, how the service is signed in to it, the index of the
model's tier, the provider's position among those usable, when the
model was released, in milliseconds, 0 when unknown, its family, its
version, a list of numbers or nil, and whether it is outdated (see
`drover-cheap-versions')."
  (let ((entries (make-hash-table :test #'equal))
        (order (drover-cheap--order kind))
        (position 0)
        (dates (drover-cheap--release-dates models))
        (newest (make-hash-table :test #'equal))
        (candidates nil))
    (dolist (provider providers)
      (let ((id (and (consp provider) (alist-get 'id provider))))
        (when (and (stringp id) (not (equal (alist-get 'activation provider) "disabled"))
                   (not (gethash id entries)))
          (let* ((auth (drover-cheap-provider-auth provider auths))
                 (class (drover-cheap-provider-class id auth kind)))
            (when class
              (puthash id (list class auth provider (cl-incf position)) entries))))))
    (dolist (model models)
      (when-let* (((consp model))
                  ((drover-cheap--usable-p model))
                  (entry (gethash (alist-get 'providerID model) entries))
                  (tier (drover-cheap--tier model)))
        (let* ((family (drover-cheap--family model))
               (version (drover-cheap--version model family)))
          (when (and family (drover-cheap--newer-p version (gethash family newest)))
            (puthash family version newest))
          (push (list :model model :provider (nth 2 entry) :class (car entry)
                      :rank (cl-position (car entry) order) :auth (nth 1 entry)
                      :tier tier :position (nth 3 entry)
                      :released (drover-cheap--released-of model dates)
                      :family family :version version)
                candidates))))
    (dolist (candidate candidates)
      (let ((newest (gethash (plist-get candidate :family) newest)))
        (nconc candidate (list :outdated (and newest (drover-cheap--newer-p newest (plist-get candidate :version))
                                              t)))))
    (nreverse candidates)))

(defun drover-cheap--describe (candidate)
  "Return the plist describing CANDIDATE, of `drover-cheap--candidates'."
  (let* ((model (plist-get candidate :model))
         (provider-id (alist-get 'providerID model))
         (id (alist-get 'id model))
         (released (plist-get candidate :released))
         (version (plist-get candidate :version)))
    (list :model (concat provider-id "/" id)
          :provider-id provider-id
          :provider-name (alist-get 'name (plist-get candidate :provider))
          :id id
          :name (alist-get 'name model)
          :family (alist-get 'family model)
          :tier (car (nth (plist-get candidate :tier) drover-cheap-families))
          :class (plist-get candidate :class)
          :auth (plist-get candidate :auth)
          :released (and (> released 0) released)
          :version (and version (mapconcat #'number-to-string version "."))
          :outdated (plist-get candidate :outdated)
          :variants (delq nil (mapcar (lambda (variant)
                                        (let ((name (and (consp variant) (alist-get 'id variant))))
                                          (and (stringp name) name)))
                                      (alist-get 'variants model))))))

(defun drover-cheap--families (quick)
  "Return the tiers of cheap models in the order a request tries them.
`drover-cheap-families', those of `drover-cheap-quick-tiers' first
for a QUICK request, someone waiting for it."
  (if (not quick)
      drover-cheap-families
    (let ((first (seq-keep (lambda (tier) (assq tier drover-cheap-families)) drover-cheap-quick-tiers)))
      (append first (seq-remove (lambda (entry) (memq entry first)) drover-cheap-families)))))

(defun drover-cheap-rank (models providers auths &optional kind quick)
  "Return every cheap model of MODELS a host of KIND may choose, best first.
MODELS and PROVIDERS are the service's model and provider catalogs,
AUTHS how it is signed in to its integrations (see
`drover-cheap-provider-auth'); KIND defaults to
`drover-cheap-host-kind'.  A model may be chosen when its provider is
of a class of KIND's order (see `drover-cheap-provider-orders') and
it is of a tier of `drover-cheap-families'.  The current come first
\(see `drover-cheap-versions'), then the provider of the class first in
KIND's order, then the tier, those of `drover-cheap-quick-tiers' first
when QUICK is non-nil, for a request someone waits for; see
`drover-cheap--better-p'.  A model
listed without its date released takes the date the catalog gives its
name elsewhere.  Each model is a plist: :model, \"PROVIDER/ID\";
:provider-id, :provider-name, :id, :name, :family, :tier, :class,
:auth, :released, in milliseconds or nil, :version, the version its
identifier tells, as \"5.5\", or nil, :outdated, non-nil when a newer
version of its family is offered, and :variants, the names of its
variants."
  (let ((drover-cheap-families (drover-cheap--families quick)))
    (mapcar #'drover-cheap--describe
            (sort (drover-cheap--candidates models providers auths (or kind drover-cheap-host-kind))
                  :lessp #'drover-cheap--better-p))))

(defun drover-cheap-chain (models providers auths &optional kind quick)
  "Return the models a host of KIND tries in turn, the best of each provider.
The models of MODELS as `drover-cheap-rank' ranks them, from PROVIDERS
and AUTHS, as it takes them, for a QUICK request when non-nil, a
provider's best alone: what makes a model unavailable, a quota, a
login, an outage, is mostly its provider's, so that its other models
would fail as well."
  (let ((seen nil))
    (seq-filter (lambda (model)
                  (unless (member (plist-get model :provider-id) seen)
                    (push (plist-get model :provider-id) seen)))
                (drover-cheap-rank models providers auths kind quick))))

(defun drover-cheap-resolve (models providers auths &optional kind quick)
  "Return the cheap model of MODELS a host of KIND would choose, or nil.
The first of `drover-cheap-chain' of MODELS, PROVIDERS and AUTHS, for
a QUICK request when non-nil, with :fallbacks, the models of the chain
after it, each described as the first is (see `drover-cheap-rank')."
  (when-let* ((chain (drover-cheap-chain models providers auths kind quick)))
    (append (car chain) (list :fallbacks (cdr chain)))))

(defun drover-cheap-none-reason (&optional kind)
  "Return why no cheap model resolves for a host of KIND, a line."
  (let ((kind (or kind drover-cheap-host-kind)))
    (if (drover-cheap--order kind)
        (format "no provider of %s (%s host) offers a model of %s"
                (mapconcat #'symbol-name (drover-cheap--order kind) ", ")
                kind
                (mapconcat (lambda (tier) (symbol-name (car tier))) drover-cheap-families ", "))
      (format "`drover-cheap-provider-orders' has no order for a %s host" kind))))

;;;; This host's

(defvar drover-cheap--auths nil
  "How the local service is signed in to its integrations, as last read, or nil.
\(EPOCH . AUTHS): AUTHS as `drover-cheap-provider-auth' takes them, read
as of EPOCH, a value of `drover-cheap--epoch'.")

(defvar drover-cheap--epoch 0
  "Count of the changes the local service told of its integrations.")

(defvar drover-cheap--waiters nil
  "Callbacks waiting for the integrations being read, newest first.")

(defvar drover-cheap--resolved nil
  "The cheap model last resolved, (KEY . ANSWER), or nil.
KEY is what it was resolved from (see `drover-cheap--key'), ANSWER the
plist of `drover-cheap-resolve', or (:none REASON).")

(defvar drover-cheap--resolved-quick nil
  "The cheap model last resolved for quick requests, as `drover-cheap--resolved'.
Those someone waits for: see `drover-cheap-quick-tiers'.")

(defvar drover-cheap--following nil
  "Non-nil once the changes of the local service's integrations are followed.")

(defun drover-cheap--directory ()
  "Return the directory whose catalogs are read: the user's home."
  (file-name-as-directory (expand-file-name "~")))

(defun drover-cheap--env (name)
  "Return the environment variable NAME, nil when unset or empty."
  (let ((value (getenv name)))
    (and value (not (string-empty-p value)) value)))

(defun drover-cheap--config-directory ()
  "Return the global configuration directory of this host's OpenCode service.
As the service finds it: $OPENCODE_CONFIG_DIR, else opencode under
$XDG_CONFIG_HOME or ~/.config, an empty variable counting as unset."
  (file-name-as-directory
   (expand-file-name (or (drover-cheap--env "OPENCODE_CONFIG_DIR")
                         (expand-file-name "opencode" (or (drover-cheap--env "XDG_CONFIG_HOME") "~/.config"))))))

(defun drover-cheap--local (function &rest arguments)
  "Call FUNCTION with ARGUMENTS for the local OpenCode service."
  (if (fboundp 'opencode-call-with-service)
      (apply #'opencode-call-with-service nil function arguments)
    (apply function arguments)))

(defun drover-cheap--remote-p ()
  "Return non-nil when the running code works for another OpenCode service."
  (and (fboundp 'opencode-service-remote-p) (opencode-service-remote-p)))

(defun drover-cheap-service-running-p ()
  "Return non-nil when this host's OpenCode service runs, as registered.
Nothing here ever starts it."
  (require 'opencode-service)
  (when-let* ((registration (opencode-service-read-registration))
              (pid (plist-get registration :pid)))
    ;; Timers and answers run where the selected window is: in a remote
    ;; directory, its host would be asked, with a connection made first.
    (let ((default-directory temporary-file-directory))
      (and (natnump pid) (process-attributes pid) t))))

(defun drover-cheap--integrations-changed (&rest _)
  "Note that the local service's integrations may have changed.
For opencode.el's events, and the provider catalog read here changed
\(see `drover-cheap--catalog-changed')."
  (drover-with-reporting "cheap model"
    (unless (drover-cheap--remote-p)
      (cl-incf drover-cheap--epoch)
      (when (bound-and-true-p drover-cheap-title-mode)
        (drover-cheap--title-schedule)))))

(defun drover-cheap--catalog-changed (kind directory)
  "Note that the KIND catalog of DIRECTORY changed, when it is one read here.
For `opencode-catalog-changed-functions'.  Of the local service's
catalogs, only the model and provider catalogs of
`drover-cheap--directory' are read: a change of the provider catalog
may change how the service is signed in, so the integrations are read
again; one of the model catalog may change the cheap model alone.  Other
kinds and locations change neither: the drover list fetches the
catalogs of every session's location, and each arriving, or changing,
once had the integrations read again."
  (drover-with-reporting "cheap model"
    (when (and (memq kind '(model provider))
               (stringp directory)
               (not (drover-cheap--remote-p))
               (equal directory (drover-cheap--local #'opencode-normalize-directory (drover-cheap--directory))))
      (if (eq kind 'provider)
          (drover-cheap--integrations-changed)
        (when (bound-and-true-p drover-cheap-title-mode)
          (drover-cheap--title-schedule))))))

(defun drover-cheap--follow ()
  "Follow the changes of the local service's integrations, once."
  (unless drover-cheap--following
    (setq drover-cheap--following t)
    (require 'opencode-events)
    (opencode-events-register "integration.updated" #'drover-cheap--integrations-changed)
    (opencode-events-register "server.connected" #'drover-cheap--integrations-changed)
    (add-hook 'opencode-catalog-changed-functions #'drover-cheap--catalog-changed)))

;; A drover before took every catalog's change for one of the
;; integrations: loaded over it, follow the catalogs as this one does.
(when (and (boundp 'opencode-catalog-changed-functions)
           (memq #'drover-cheap--integrations-changed opencode-catalog-changed-functions))
  (remove-hook 'opencode-catalog-changed-functions #'drover-cheap--integrations-changed)
  (add-hook 'opencode-catalog-changed-functions #'drover-cheap--catalog-changed))

(defun drover-cheap--settle-auths (failure)
  "Call the callbacks waiting for the integrations, with FAILURE or nil."
  (let ((waiters (nreverse drover-cheap--waiters)))
    (setq drover-cheap--waiters nil)
    (dolist (waiter waiters)
      (drover-with-reporting "cheap model"
        (funcall waiter failure)))))

(defun drover-cheap--fetch-auths (then)
  "Call THEN once the local service's integrations are read.
THEN gets nil, or a failure, a line.  They are read again when the
service told of a change since."
  (if (and drover-cheap--auths (eql (car drover-cheap--auths) drover-cheap--epoch))
      (funcall then nil)
    (push then drover-cheap--waiters)
    (unless (cdr drover-cheap--waiters)
      (drover-cheap--follow)
      (require 'opencode-http)
      (let ((epoch drover-cheap--epoch))
        (condition-case err
            (opencode-request
             'get "/api/integration" :directory nil :buffer nil
             :then (lambda (response)
                     (drover-with-reporting "cheap model"
                       (setq drover-cheap--auths
                             (cons epoch (drover-cheap-integration-auths (opencode-request-data response))))
                       (drover-cheap--settle-auths nil)))
             :else (lambda (error)
                     (drover-with-reporting "cheap model"
                       ;; A service telling no integrations: a route missing, not an error.
                       (if (and (eql (opencode-error-status error) 404) (not (opencode-error-tag error)))
                           (progn (setq drover-cheap--auths (cons epoch 'unknown))
                                  (drover-cheap--settle-auths nil))
                         (drover-cheap--settle-auths (opencode-error-describe error))))))
          (error (drover-cheap--settle-auths (drover-error-message err))))))))

(defun drover-cheap--key (&optional quick)
  "Return what this host's cheap model is resolved from, compared with `equal'.
For a QUICK request, someone waiting for it, when non-nil."
  (list (bound-and-true-p opencode-catalog-generation) (car drover-cheap--auths)
        drover-cheap-host-kind drover-cheap-provider-classes drover-cheap-provider-orders
        drover-cheap-excluded-providers drover-cheap-excluded-models drover-cheap-families
        drover-cheap-versions drover-cheap-premium-regexp (and quick drover-cheap-quick-tiers)))

(defun drover-cheap--ready-p ()
  "Return non-nil when the local service's catalogs and integrations are read."
  (let ((directory (drover-cheap--directory)))
    (and drover-cheap--auths
         (fboundp 'opencode-catalog-cached-p)
         (drover-cheap--local #'opencode-catalog-cached-p 'model directory)
         (drover-cheap--local #'opencode-catalog-cached-p 'provider directory))))

(defun drover-cheap--answer (&optional quick)
  "Return this host's cheap model, from what was read, or (:none REASON).
For a QUICK request, someone waiting for it, when non-nil (see
`drover-cheap-quick-tiers').  It is resolved again only once a
catalog, the integrations or the options changed."
  (let ((key (drover-cheap--key quick))
        (place (if quick 'drover-cheap--resolved-quick 'drover-cheap--resolved)))
    (unless (equal (car (symbol-value place)) key)
      (let* ((directory (drover-cheap--directory))
             (models (drover-cheap--local #'opencode-catalog 'model directory))
             (providers (drover-cheap--local #'opencode-catalog 'provider directory)))
        (set place (cons key (or (drover-cheap-resolve models providers (cdr drover-cheap--auths) nil quick)
                                 (list :none (drover-cheap-none-reason)))))))
    (cdr (symbol-value place))))

(defun drover-model-cheap-fetch (callback &optional quick)
  "Call CALLBACK once with this host's cheap model, reading what it needs.
CALLBACK gets the plist of `drover-cheap-resolve', for a QUICK request
when non-nil (see `drover-cheap-quick-tiers'), (:none REASON) when
no model resolves, or (:failure MESSAGE) when the local service does
not run or its catalogs could not be read.  The catalogs read are the
local service's, through opencode.el's cache; it is never started.
CALLBACK may be called before this returns."
  (if (not (drover-cheap-service-running-p))
      (funcall callback (list :failure "OpenCode's service does not run"))
    (require 'opencode-session)
    (let ((pending 3)
          (failure nil)
          (directory (drover-cheap--directory)))
      (cl-flet ((done (&optional message)
                  (when (and message (not failure)) (setq failure message))
                  (when (zerop (cl-decf pending))
                    (drover-with-reporting "cheap model"
                      (funcall callback (if failure
                                            (list :failure failure)
                                          (drover-cheap--answer quick)))))))
        (drover-cheap--local
         (lambda ()
           (dolist (kind '(model provider))
             (condition-case err
                 (opencode-catalog-fetch kind (lambda (_) (done)) directory
                                         (lambda (error) (done (opencode-error-describe error))))
               (error (done (drover-error-message err)))))
           (drover-cheap--fetch-auths #'done)))))))

;;;###autoload
(defvar drover-cheap--signed-in-waiters nil
  "Callbacks of `drover-cheap-signed-in' waiting for a read, newest first.
t alone while a read is under way that none waits for.")

(defun drover-cheap-signed-in (provider-id &optional then)
  "Return how this host's OpenCode service is signed in to PROVIDER-ID.
`subscription' for a login, such as ChatGPT's or Claude's, `api' for a
key, `plugin' for a provider of no integration, as
`drover-cheap-provider-auth' tells it, nil for a provider the service
does not know or cannot use.  `unknown' while the provider catalog and
the integrations are not read, as of their last change: they are read
in the background, the local service running, and THEN, if any, is
called without argument once they are, so that what depended on the
answer is made anew.  A read under way is not started again, and THEN
waiting for it already, the same function (`eq'), is not queued again:
each function waiting is called once per read, however many providers
it asked of meanwhile."
  (if (and (drover-cheap--ready-p) (eql (car drover-cheap--auths) drover-cheap--epoch))
      (when-let* ((provider (seq-find (lambda (provider)
                                        (and (consp provider) (equal (alist-get 'id provider) provider-id)))
                                      (drover-cheap--local #'opencode-catalog 'provider
                                                           (drover-cheap--directory)))))
        (drover-cheap-provider-auth provider (cdr drover-cheap--auths)))
    (if drover-cheap--signed-in-waiters
        (let ((waiters (and (listp drover-cheap--signed-in-waiters) drover-cheap--signed-in-waiters)))
          ;; Callers ask once per provider they price: queued as often,
          ;; one read ran them thousands of times on 2026-11-25.
          (when (and then (not (memq then waiters)))
            (setq drover-cheap--signed-in-waiters (cons then waiters))))
      (when (drover-cheap-service-running-p)
        (setq drover-cheap--signed-in-waiters (if then (list then) t))
        (condition-case err
            (drover-model-cheap-fetch
             (lambda (result)
               (let ((waiters (and (listp drover-cheap--signed-in-waiters)
                                   (reverse drover-cheap--signed-in-waiters))))
                 (setq drover-cheap--signed-in-waiters nil)
                 (unless (plist-get result :failure)
                   (dolist (waiter waiters)
                     (drover-with-reporting "OpenCode's logins"
                       (funcall waiter)))))))
          (error (setq drover-cheap--signed-in-waiters nil)
                 (signal (car err) (cdr err))))))
    'unknown))

;;;###autoload
(defun drover-model-cheap (&optional interactive)
  "Return the cheap model of this host, or nil when none resolves or is known.
The model is the plist of `drover-cheap-resolve', as the local OpenCode
service's catalogs and the providers it is signed in to give it, for a
host of `drover-cheap-host-kind'; resolved again once they change.
While what it needs is not read, nil, and it is read in the background,
the local service running.  Interactively, or with INTERACTIVE
non-nil, wait for it, `drover-cheap-timeout' seconds at most, and tell
the model, or why there is none."
  (interactive "p")
  (if (not interactive)
      (progn
        (unless (and (drover-cheap--ready-p) (eql (car drover-cheap--auths) drover-cheap--epoch))
          (when (drover-cheap-service-running-p)
            (drover-model-cheap-fetch #'ignore)))
        (when (drover-cheap--ready-p)
          (let ((answer (drover-cheap--answer)))
            (unless (plist-get answer :none) answer))))
    (let ((answer :pending)
          (deadline (+ (float-time) drover-cheap-timeout)))
      (drover-model-cheap-fetch (lambda (result) (setq answer result)))
      (while (and (eq answer :pending) (< (float-time) deadline))
        (accept-process-output nil 0.05))
      (cond
       ((eq answer :pending)
        (drover-message "The catalogs of OpenCode's service did not come in %s s" drover-cheap-timeout)
        nil)
       ((plist-get answer :failure)
        (drover-message "No cheap model known: %s" (plist-get answer :failure))
        nil)
       ((plist-get answer :none)
        (drover-message "No cheap model on this %s host: %s" drover-cheap-host-kind (plist-get answer :none))
        nil)
       (t
        (let* ((quick (drover-cheap--answer t))
               (named (drover-cheap--named-at answer drover-cheap-variant))
               (quick-named (and (not (plist-get quick :none))
                                 (drover-cheap--named-at quick drover-cheap-quick-variant))))
          (drover-message "Cheap model of this %s host: %s (%s), %s, %s%s%s%s"
                          drover-cheap-host-kind
                          named
                          (or (plist-get answer :name) (plist-get answer :id))
                          (or (plist-get answer :provider-name) (plist-get answer :provider-id))
                          (plist-get answer :class)
                          (if-let* ((released (plist-get answer :released)))
                              (format-time-string ", released %F" (/ released 1000.0))
                            "")
                          (if-let* ((fallbacks (plist-get answer :fallbacks)))
                              (format "; then %s"
                                      (mapconcat (lambda (model) (plist-get model :model))
                                                 (seq-take fallbacks (max 0 (1- drover-cheap-attempts)))
                                                 ", "))
                            "")
                          (if (or (null quick-named) (equal quick-named named))
                              ""
                            (format "; for requests someone waits for, %s" quick-named))))
        answer)))))

(defun drover-cheap--named-at (model variant)
  "Return MODEL, a plist of `drover-cheap-rank', named with the VARIANT it runs at.
VARIANT as `drover-cheap-variant' takes it."
  (if-let* ((name (drover-cheap--variant model variant)))
      (format "%s at %s" (plist-get model :model) name)
    (plist-get model :model)))

;;;; Asking it

(defvar drover-cheap--former-path nil
  "Non-nil once the service knew stateless generation by its former path alone.
Services before 2.2 answer POST /api/experimental/generate, which later
ones keep as an alias of /api/experimental/generate/text.")

(defun drover-cheap-fold-system (prompt system)
  "Return PROMPT under the instructions SYSTEM, as one prompt.
OpenCode's stateless generation takes a prompt alone, no system
prompt: SYSTEM, when neither nil nor blank, comes first, then a blank
line and PROMPT."
  (if (and (stringp system) (not (string-blank-p system)))
      (concat (string-trim system) "\n\n" prompt)
    prompt))

(defun drover-cheap--named (model)
  "Return MODEL, \"PROVIDER/ID\", as a plist of `drover-cheap-rank', or nil.
Its variants are not known: a variant asked is sent as it is."
  (let ((slash (and (stringp model) (string-search "/" model))))
    (and slash (> slash 0) (< (1+ slash) (length model))
         (list :model model :provider-id (substring model 0 slash) :id (substring model (1+ slash))
               :variants t))))

(defun drover-cheap--variant (model variant)
  "Return the variant MODEL runs at for VARIANT, a name, or nil for its default.
MODEL is a plist of `drover-cheap-rank'.  VARIANT is a name, a list
of names, the first MODEL offers, or nil.  A model named by its
caller, whose variants are not known, runs at the first name."
  (let ((names (ensure-list variant))
        (offered (plist-get model :variants)))
    (if (eq offered t)
        (car names)
      (seq-find (lambda (name) (member name offered)) names))))

(defun drover-cheap--ref (model variant)
  "Return MODEL, a plist of `drover-cheap-rank', as OpenCode's model reference.
It names the variant of VARIANT it runs at, if any (see
`drover-cheap--variant')."
  `((providerID . ,(plist-get model :provider-id))
    (id . ,(plist-get model :id))
    ,@(when-let* ((name (drover-cheap--variant model variant)))
        `((variant . ,name)))))

(defconst drover-cheap--load-interval 0.25
  "Seconds between two reads of the models of a location loading.")

(defun drover-cheap--await-model (model then)
  "Call THEN once the location generating lists MODEL, or will not.
MODEL is a plist of `drover-cheap-rank'.  OpenCode's stateless
generation runs in the location of the service's global configuration
directory (`drover-cheap--config-directory'), whatever directory a
request names.  The service unloads that location once idle, and loads
it again as asked, its plugins after it: until they load, it knows
none of their models, such as Copilot's, which a built-in plugin lists.
OpenCode waits for none of them: the client is to make sure what it
asks is loaded.

So the models of that location are read until they hold MODEL, or hold
other models of its provider, which then loaded without it, or until
`drover-cheap-load-wait' seconds passed.  THEN gets non-nil when MODEL
is listed, nil otherwise, a failure to read them included.  Return a
function cancelling the wait: THEN is then never called."
  (let ((deadline (+ (float-time) drover-cheap-load-wait))
        (provider (plist-get model :provider-id))
        (id (plist-get model :id))
        (directory (drover-cheap--config-directory))
        (settled nil)
        (timer nil))
    (cl-labels
        ((settle (listed)
           (unless settled
             (setq settled t)
             (funcall then listed)))
         (of-provider-p (entry)
           (and (consp entry) (equal (alist-get 'providerID entry) provider)))
         (seen (models)
           (let ((models (and (listp models) models)))
             (cond
              ((seq-some (lambda (entry) (and (of-provider-p entry) (equal (alist-get 'id entry) id))) models)
               (settle t))
              ((or (seq-some #'of-provider-p models) (>= (float-time) deadline))
               (settle nil))
              (t
               (setq timer (run-with-timer drover-cheap--load-interval nil
                                           (lambda ()
                                             (drover-with-reporting "cheap model"
                                               (setq timer nil)
                                               (fetch)))))))))
         (fetch ()
           (unless settled
             (condition-case nil
                 (opencode-call-with-service
                  nil #'opencode-request 'get "/api/model"
                  :directory directory :buffer nil :timeout (max 1 drover-cheap-load-wait)
                  :then (lambda (response)
                          (drover-with-reporting "cheap model"
                            (unless settled (seen (opencode-request-data response)))))
                  :else (lambda (_error)
                          (drover-with-reporting "cheap model"
                            (settle nil))))
               (error (settle nil))))))
      (fetch)
      (lambda ()
        (setq settled t)
        (when (timerp timer)
          (cancel-timer timer)
          (setq timer nil))))))

(defun drover-cheap-fallback-p (error)
  "Return non-nil when ERROR, of a generation, leaves another model to ask.
ERROR is an `opencode-error'.  A model or a provider unavailable, out
of quota or not signed in, a model or provider the service does not
know or cannot run, the service unable to reach the provider, or
failing on the request, an unknown error with a status of 500 or more,
as when the plugin serving a provider breaks, no answer in time:
another model may answer.  Content a provider's filter refused, a
request a provider or the service found invalid, the service refusing
the request: any model would fail alike.  A service before 2.2 tells a
model it cannot select as an invalid request (see
`drover-cheap--former-path'), and an opencode.el not keeping an
error's object tells no provider error's reason, taken then for an
unavailable provider."
  (let* ((data (and (fboundp 'opencode-error-data) (opencode-error-data error)))
         (data (and (consp data) data))
         (status (opencode-error-status error)))
    (pcase (opencode-error-tag error)
      ("ProviderRequestError"
       (not (member (alist-get 'reason data) '("content_filter" "invalid_request"))))
      ((or "ModelNotFoundError" "ProviderNotFoundError" "UnsupportedModelError" "ServiceUnavailableError") t)
      ("InvalidRequestError"
       (let ((field (alist-get 'field data)))
         (if (stringp field) (string-prefix-p "model" field) drover-cheap--former-path)))
      ((or 'nil "UnknownError") (or (null status) (>= status 500)))
      (_ nil))))

;;;###autoload
(cl-defun drover-cheap-generate (prompt system callback
                                        &key model quick
                                        (variant (if quick drover-cheap-quick-variant drover-cheap-variant))
                                        (timeout drover-cheap-request-timeout)
                                        (attempts drover-cheap-attempts))
  "Have this host's cheap model write what PROMPT asks, then call CALLBACK.
SYSTEM, a string or nil, gives the instructions, folded into the
prompt (see `drover-cheap-fold-system').  It is a stateless generation
of the local OpenCode service (POST /api/experimental/generate/text, or
its former path for a service without it): it makes no session, which
neither lists nor usage totals of sessions show.

The models asked are this host's cheap model, then the others of its
chain (see `drover-cheap-chain'), ATTEMPTS at most, by default
`drover-cheap-attempts': the next only when one was unavailable (see
`drover-cheap-fallback-p').  QUICK non-nil tells someone waits for the
answer, such as the user for a prompt: the chain tries the tiers of
`drover-cheap-quick-tiers' first, and asks the next model as well
whenever none answered in `drover-cheap-quick-hedge' seconds, the
first answer winning.  MODEL, \"PROVIDER/ID\", names the
one model to ask instead.  Each runs at VARIANT, a name or a list of
names, the first it offers (see `drover-cheap--variant'), by default
`drover-cheap-variant', or `drover-cheap-quick-variant' when QUICK,
and is waited for TIMEOUT seconds, by default
`drover-cheap-request-timeout'.  A model the
service does not know, once per request, is first waited for while the
service loads the location generating, `drover-cheap-load-wait' seconds
at most, and asked again once listed (see `drover-cheap--await-model').

CALLBACK is called once, later or at once, with (:text TEXT :model
MODEL :name NAME), what the model MODEL, \"PROVIDER/ID\", named NAME,
wrote, or with (:failure MESSAGE), adding :none t when no cheap model
resolves on this host.  Return a function cancelling the request:
CALLBACK is then never called, and no other model asked.  Nothing here
blocks, nor starts the service."
  (require 'opencode-http)
  (let ((done nil)
        (failures nil)
        (waited nil)
        (wait nil)
        (rest nil)
        (asking 0)
        (hedge nil)
        (text (drover-cheap-fold-system prompt system)))
    (cl-labels
        ((stop-hedge ()
           (when (timerp hedge)
             (cancel-timer hedge))
           (setq hedge nil))
         (finish (result)
           (unless done
             (setq done t)
             (stop-hedge)
             (funcall callback result)))
         (give-up ()
           (finish (list :failure (string-join (reverse failures) "; "))))
         (note (model message)
           (push (drover-bound-line (format "%s: %s" (plist-get model :model) message)) failures))
         (next ()
           ;; Ask the next model of the chain; nil when none is left.
           (when-let* ((model (and (not done) (pop rest))))
             (cl-incf asking)
             (when (and quick drover-cheap-quick-hedge rest)
               (stop-hedge)
               (setq hedge (run-with-timer drover-cheap-quick-hedge nil
                                           (lambda ()
                                             (drover-with-reporting "cheap model"
                                               (setq hedge nil)
                                               (next))))))
             (ask model)
             t))
         (answered (model response)
           (let ((answer (alist-get 'text (opencode-request-data response))))
             (if (and (stringp answer) (not (string-blank-p answer)))
                 (finish (list :text (drover-bound-text answer 400 40000)
                               :model (plist-get model :model) :name (plist-get model :name)))
               (note model "OpenCode answered no text")
               (give-up))))
         (fall (model error)
           (note model (opencode-error-describe error))
           (cl-decf asking)
           (cond
            ((not (drover-cheap-fallback-p error)) (give-up))
            ((next))
            ;; A model asked as well, someone waiting, may still answer.
            ((zerop asking) (give-up))))
         (failed (model error)
           (cond
            ((and (not drover-cheap--former-path)
                  (eql (opencode-error-status error) 404)
                  (not (opencode-error-tag error)))
             ;; No such route, rather than no such model.
             (setq drover-cheap--former-path t)
             (ask model))
            ;; The location generating may be loading: once per request.
            ((and (not waited) (equal (opencode-error-tag error) "ModelNotFoundError"))
             (setq waited t
                   wait (drover-cheap--await-model
                         model
                         (lambda (listed)
                           (setq wait nil)
                           (unless done
                             (if listed (ask model) (fall model error)))))))
            (t (fall model error))))
         (ask (model)
           (unless done
             (condition-case err
                 (opencode-call-with-service
                  nil #'opencode-request 'post
                  (if drover-cheap--former-path "/api/experimental/generate" "/api/experimental/generate/text")
                  :body `((prompt . ,text) (model . ,(drover-cheap--ref model variant)))
                  :directory nil :buffer nil :timeout timeout
                  :then (lambda (response)
                          (drover-with-reporting "cheap model"
                            (unless done (answered model response))))
                  :else (lambda (error)
                          (drover-with-reporting "cheap model"
                            (unless done (failed model error)))))
               (error (note model (drover-error-message err))
                      (give-up))))))
      (cond
       (model
        (cond
         ((not (drover-cheap-service-running-p))
          (finish (list :failure "OpenCode's service does not run")))
         ((drover-cheap--named model)
          (setq rest (list (drover-cheap--named model)))
          (next))
         (t
          (finish (list :failure (format "Not a model, PROVIDER/ID: %s" (drover-bound-line (format "%s" model))))))))
       (t
        ;; It checks the service runs, which costs 40 ms on Windows: once.
        (drover-model-cheap-fetch
         (lambda (answer)
           (cond
            (done)
            ((plist-get answer :failure) (finish (list :failure (plist-get answer :failure))))
            ((plist-get answer :none)
             (finish (list :failure (concat "no cheap model, " (plist-get answer :none)) :none t)))
            (t (setq rest (seq-take (cons answer (plist-get answer :fallbacks)) (max 1 attempts)))
               (next))))
         quick)))
      (lambda ()
        (setq done t)
        (stop-hedge)
        (when wait
          (funcall wait)
          (setq wait nil))))))

;;;; Asked by programs outside Emacs

(defconst drover-cheap--external-limit 1048576
  "Bytes at most of a request another program leaves.")

(defconst drover-cheap--external-timeout '(30 . 300)
  "Seconds a request of another program is given, (DEFAULT . MOST).")

(defvar drover-cheap--external (make-hash-table :test #'equal)
  "The requests of other programs under way, by directory.
Each value is a function cancelling the request, writing no answer.")

(defun drover-cheap--external-read (file)
  "Return the request another program left in FILE, (PROMPT SYSTEM . KEYS).
KEYS are the keywords `drover-cheap-generate' takes and their values,
:timeout among them.  Signal an error of one line when FILE holds no
request."
  (let ((attributes (file-attributes file)))
    (unless attributes
      (error "No request in %s" (abbreviate-file-name file)))
    (when (> (file-attribute-size attributes) drover-cheap--external-limit)
      (error "The request holds more than %d bytes" drover-cheap--external-limit))
    (let ((request (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8))
                       (insert-file-contents file))
                     (condition-case nil
                         (json-parse-buffer :object-type 'alist :null-object nil :false-object nil
                                            :array-type 'list)
                       (json-error (error "The request is not JSON"))))))
      (unless (listp request)
        (error "The request is not a JSON object"))
      (cl-flet ((field (name valid what)
                  (let ((value (alist-get name request)))
                    (if (or (null value) (funcall valid value))
                        value
                      ;; The program reads it: no quote turned curly by this Emacs's style.
                      (error "%s" (format "The request's %s is not %s" name what))))))
        (let ((prompt (field 'prompt #'stringp "text"))
              (model (field 'model #'stringp "PROVIDER/ID"))
              (variant (field 'variant (lambda (value)
                                         (or (stringp value)
                                             (and (proper-list-p value) (seq-every-p #'stringp value))))
                              "a name or a list of names"))
              (timeout (field 'timeout (lambda (value) (and (numberp value) (> value 0))) "a number of seconds")))
          (when (or (null prompt) (string-blank-p prompt))
            (error "The request has no prompt"))
          `(,prompt
            ,(field 'system #'stringp "text")
            :quick ,(field 'quick (lambda (value) (eq value t)) "true or false")
            ,@(and model (list :model model))
            ;; Null names the model's default, rather than the default variant.
            ,@(and (assq 'variant request) (list :variant variant))
            :timeout ,(min (or timeout (car drover-cheap--external-timeout))
                           (cdr drover-cheap--external-timeout))))))))

(defun drover-cheap--external-answer (directory result)
  "Write RESULT, of `drover-cheap-generate', as answer.json in DIRECTORY.
The file is written whole at once, its program never reading half of
it.  Nothing is written once the program removed DIRECTORY."
  (let ((object (if-let* ((text (plist-get result :text)))
                    `((text . ,text) (model . ,(or (plist-get result :model) ""))
                      ,@(and (stringp (plist-get result :name)) `((name . ,(plist-get result :name)))))
                  `((failure . ,(or (plist-get result :failure) "failed"))
                    ,@(and (plist-get result :none) '((none . t)))))))
    (condition-case err
        (let* ((coding-system-for-write 'utf-8-unix)
               (json (json-serialize object))
               (temporary (make-temp-file (expand-file-name ".answer-" directory) nil ".tmp"
                                          (if (multibyte-string-p json) json (decode-coding-string json 'utf-8)))))
          (condition-case err
              (rename-file temporary (expand-file-name "answer.json" directory) t)
            (error (ignore-errors (delete-file temporary))
                   (signal (car err) (cdr err)))))
      (file-error
       ;; The program gave up and took its directory away: nobody reads it.
       (when (file-directory-p directory)
         (signal (car err) (cdr err)))))))

;;;###autoload
(defun drover-cheap-external-generate (directory)
  "Start the request another program left in DIRECTORY, and return at once.
For a program outside Emacs, through emacsclient, as etc/drover-cheap.mjs
asks: this host's cheap model, as `drover-cheap-generate' asks it.
DIRECTORY holds request.json, a JSON object: prompt, the text;
optionally system, the instructions; quick, true when someone waits
for the answer; model, \"PROVIDER/ID\"; variant, a name, a list of
names or null; timeout, seconds, 30 by default, 300 at most.  The
file is deleted once read, so that what it asks stays no longer on
disk.  Once the model answered, or the time ran out, answer.json is
written there, whole at once: an object of text, model and name, or
of failure, a line, and none, true when no cheap model resolves on
this host.  A request under way for DIRECTORY is cancelled first.

Return \"started\".  A request that cannot be read signals one line,
which emacsclient prints, exiting 1.  Nothing shows, nothing asks."
  (condition-case err
      (drover-quietly
        (let* ((directory (file-name-as-directory (expand-file-name directory)))
               (file (expand-file-name "request.json" directory))
               (request (unwind-protect (drover-cheap--external-read file)
                          (when (file-exists-p file)
                            (delete-file file))))
               (timeout (plist-get (cddr request) :timeout))
               (settled nil)
               (cancel nil)
               (timer nil))
          (drover-cheap-external-cancel directory)
          (cl-labels ((stop ()
                        (setq settled t)
                        (when timer
                          (cancel-timer timer))
                        (remhash directory drover-cheap--external))
                      (settle (result)
                        (unless settled
                          (stop)
                          (drover-cheap--external-answer directory result))))
            (setq timer (run-with-timer timeout nil
                                        (lambda ()
                                          (drover-with-reporting "the cheap model for a program"
                                            (setq timer nil)
                                            (when cancel
                                              (funcall cancel))
                                            (settle (list :failure (format "no answer within %s s" timeout)))))))
            (puthash directory
                     (lambda ()
                       (unless settled
                         (stop)
                         (when cancel
                           (funcall cancel))))
                     drover-cheap--external)
            (condition-case err
                (setq cancel (apply #'drover-cheap-generate (car request) (cadr request)
                                    (lambda (result)
                                      (drover-with-reporting "the cheap model for a program"
                                        (settle result)))
                                    (cddr request)))
              (error (stop)
                     (signal (car err) (cdr err)))))
          "started"))
    (error (user-error "%s" (or (drover-bound-line (drover-error-message err) 500) "failed")))))

;;;###autoload
(defun drover-cheap-external-cancel (directory)
  "Cancel the request another program left in DIRECTORY, if under way.
Return \"cancelled\", or \"none\" when none of DIRECTORY is under way.
No answer is written: the program gave up."
  (if-let* ((key (file-name-as-directory (expand-file-name directory)))
            (cancel (gethash key drover-cheap--external)))
      (progn (funcall cancel) "cancelled")
    "none"))

;;;; OpenCode's titles

(defconst drover-cheap--title-schema "https://opencode.ai/config.json"
  "The schema the file of `drover-cheap-title-mode' names.")

(defvar drover-cheap--title-timer nil
  "Timer of the next update of the model of OpenCode's titles, or nil.")

(defvar drover-cheap--title-foreign nil
  "The file of `drover-cheap-title-mode' found holding more, once told.")

(defun drover-cheap-title-file ()
  "Return the file naming the model of OpenCode's titles.
See the option `drover-cheap-title-file'."
  (expand-file-name
   (or drover-cheap-title-file
       (expand-file-name "opencode.json" (drover-cheap--config-directory)))))

(defun drover-cheap-title-config (model)
  "Return the configuration having OpenCode title sessions with MODEL.
MODEL is a plist of `drover-cheap-resolve', run at `drover-cheap-variant'
when it offers it.  The configuration, an alist for `json-serialize',
sets the model of the title agent alone, by provider and identifier,
since an identifier may hold a slash."
  (let ((ref (drover-cheap--ref model drover-cheap-variant)))
    `((,(intern "$schema") . ,drover-cheap--title-schema)
      (agents (title (model (providerID . ,(alist-get 'providerID ref))
                            (model . ,(alist-get 'id ref))
                            ,@(and (alist-get 'variant ref)
                                   `((variant . ,(alist-get 'variant ref))))))))))

(defun drover-cheap--title-own-p (text)
  "Return non-nil when TEXT holds only what `drover-cheap-title-mode' writes.
That is the schema and the model of the title agent, or nothing."
  (or (string-blank-p text)
      (condition-case nil
          (let ((data (json-parse-string text :object-type 'alist)))
            (and (consp data)
                 (null (seq-difference (mapcar #'car data) (list (intern "$schema") 'agents)))
                 (let ((agents (alist-get 'agents data)))
                   (and (consp agents)
                        (equal (mapcar #'car agents) '(title))
                        (let ((title (alist-get 'title agents)))
                          (and (consp title) (equal (mapcar #'car title) '(model))))))))
        (json-parse-error nil))))

(defun drover-cheap--title-write (file text)
  "Replace FILE with TEXT at once, OpenCode never reading half of it."
  (make-directory (file-name-directory file) t)
  (let* ((coding-system-for-write 'utf-8-unix)
         ;; Not opencode.json: OpenCode reads the name alone.
         (temporary (make-temp-file (expand-file-name ".drover-title-" (file-name-directory file))
                                    nil ".tmp" text)))
    (condition-case err
        (progn
          ;; As a file written in place would be, not private.
          (set-file-modes temporary (logand #o666 (default-file-modes)))
          (rename-file temporary file t))
      (error (delete-file temporary)
             (signal (car err) (cdr err))))))

(defun drover-cheap-title-apply (answer)
  "Have OpenCode title sessions with ANSWER, of `drover-model-cheap-fetch'.
A model is written to the file of `drover-cheap-title-file', when it
changed; no model deletes the file, OpenCode then titling sessions as
it does by default.  A failure to read the catalogs leaves the file as
it is, as does a file holding more than what is written here, which is
said once."
  (unless (plist-get answer :failure)
    (let* ((file (drover-cheap-title-file))
           (text (and (not (plist-get answer :none))
                      (concat (json-serialize (drover-cheap-title-config answer)) "\n")))
           (current (and (file-readable-p file)
                         (with-temp-buffer
                           (let ((coding-system-for-read 'utf-8))
                             (insert-file-contents file))
                           (buffer-string)))))
      (cond
       ((equal text current))
       ((and current (not (drover-cheap--title-own-p current)))
        (unless (equal drover-cheap--title-foreign file)
          (setq drover-cheap--title-foreign file)
          (drover-warn "%s holds more than the model of OpenCode's titles: left as it is"
                       (abbreviate-file-name file))))
       (text (drover-cheap--title-write file text))
       (current (delete-file file))))))

(defun drover-cheap--title-update ()
  "Name this host's cheap model for OpenCode's titles, reading what it needs."
  (setq drover-cheap--title-timer nil)
  (drover-with-reporting "OpenCode's title model"
    (when (bound-and-true-p drover-cheap-title-mode)
      (drover-model-cheap-fetch
       (lambda (answer)
         (drover-with-reporting "OpenCode's title model"
           (when drover-cheap-title-mode
             (drover-cheap-title-apply answer))))))))

(defun drover-cheap--title-schedule ()
  "Update the model of OpenCode's titles soon, once for changes coming together."
  (when (timerp drover-cheap--title-timer)
    (cancel-timer drover-cheap--title-timer))
  (setq drover-cheap--title-timer (run-with-timer 1 nil #'drover-cheap--title-update)))

;;;###autoload
(define-minor-mode drover-cheap-title-mode
  "Have OpenCode title sessions with this host's cheap model.
OpenCode names a session with its title agent, from its first prompt
and as asked later from the conversation, on a small model of the
session's provider it picks, or the free one GitHub Copilot offers for
it.  This mode names the model of the title agent instead, in the file
of `drover-cheap-title-file': this host's cheap model (see
`drover-model-cheap'), at `drover-cheap-variant', named again as the
service's catalogs and integrations change it.  When it fails,
OpenCode asks the session's own model.  Turning the mode off deletes
the file, OpenCode then titling sessions as it does by default.

Only the local service reads the file; each host names its own."
  :global t
  :group 'drover-cheap
  (when (timerp drover-cheap--title-timer)
    (cancel-timer drover-cheap--title-timer)
    (setq drover-cheap--title-timer nil))
  (if drover-cheap-title-mode
      (progn
        (drover-cheap--follow)
        (drover-cheap--title-schedule))
    (drover-cheap-title-apply (list :none "off"))))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode names the model anew; turned off, it would
;; delete the file OpenCode reads.
(put 'drover-cheap-title-mode 'restart-on-reload t)

(defun drover-cheap-unload-function ()
  "Stop following the local service's integrations, and the requests of programs."
  (when (timerp drover-cheap--title-timer)
    (cancel-timer drover-cheap--title-timer))
  (mapc #'funcall (hash-table-values drover-cheap--external))
  (when drover-cheap--following
    (opencode-events-unregister "integration.updated" #'drover-cheap--integrations-changed)
    (opencode-events-unregister "server.connected" #'drover-cheap--integrations-changed)
    (remove-hook 'opencode-catalog-changed-functions #'drover-cheap--catalog-changed))
  nil)

(provide 'drover-cheap)
;;; drover-cheap.el ends here
