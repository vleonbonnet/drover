;;; drover-budget.el --- The spend caps of providers, and warnings before them  -*- lexical-binding: t; -*-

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

;; A provider may cap what you spend in a period, and refuse every
;; request past the cap until the period ends.  `drover-budget-mode'
;; shows such budgets in the global status (see `global-status-mode'):
;; the spend and the cap, and while over the cap, until when.  It tells
;; you on the desktop, through `drover-notify-function', as a budget
;; passes each of `drover-budget-thresholds' percent of its cap, once a
;; threshold in each period.
;;
;; Each budget comes from a source of `drover-budget-sources', an HTTP
;; URL on this host that serves the numbers its provider counts, read
;; every `drover-budget-interval' seconds through curl, never waiting.
;; What was read and told is kept in `budget.eld' of
;; `drover-state-directory': a source that cannot be read leaves the
;; last numbers shown, with when they were read, and a restart tells
;; nothing again.  Numbers of a period that ended show no more.
;;
;; The host whose `drover-budget-sources' names a budget owns it: it
;; alone tells you, on its desktop and through the phones it pushes to
;; (see drover-remote-push.el).  Its peers show its budgets as it tells
;; them (see drover-remote-budget.el), as last told while it is not
;; connected, and tell nothing, so that each threshold is told once
;; whatever the hosts.  Name a budget's source on one host only.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'global-status)
(require 'drover-core)
(require 'drover-command)
(require 'drover-notify)

(declare-function drover-remote-budget-follow-all "drover-remote-budget" ())
(defvar drover-remote-mode)
(defcustom drover-budget-sources nil
  "The spend caps drover shows and warns of, each a plist.

 :name   a string naming the budget in drover's state, such as \"gateway\"
 :label  what the global status and notifications call it
 :url    an HTTP URL on this host

The URL answers a JSON object whose member `budget' holds `spend' and
`max', the spend of the period and its cap, in US dollars, and
`resetAt' and `readAt', when the period ends and when the numbers were
read, in seconds since the epoch.  `max' and `resetAt' are null for a
budget without a cap or a period, and `budget' is null before its
source read it."
  :type '(repeat (plist :options ((:name string) (:label string) (:url string))))
  :group 'drover)

(defcustom drover-budget-thresholds '(80 95 100)
  "Percents of a cap at which drover tells you, once each in a period.
100 is the cap itself, from which the provider refuses requests."
  :type '(repeat number)
  :group 'drover)

(defcustom drover-budget-interval 120
  "Seconds between two reads of each source of `drover-budget-sources'."
  :type 'number
  :group 'drover)

(defcustom drover-budget-curl "curl"
  "The curl program reading the sources of `drover-budget-sources'."
  :type 'string
  :group 'drover)

(defvar drover-budget-mode)

(defcustom drover-budget-icon "\U0001F9FE" ; receipt
  "Icon of the budgets in the global status.
`drover-budget-mode' shows it with the most pressing budget.  It is one
emoji drawn in colour, as `global-status-define' requires of every icon."
  :type 'string
  :initialize #'custom-initialize-default
  ;; Shown first: an icon the global status refuses leaves the value as it was.
  :set (lambda (symbol value)
         (when (bound-and-true-p drover-budget-mode)
           (drover-budget--define value))
         (set-default-toplevel-value symbol value))
  :group 'drover)

(defvar drover-budget-fetch-function #'drover-budget--fetch
  "Function reading a source of `drover-budget-sources'.
It is called with the source's URL and a callback, returns at once, and
calls the callback once, later, with the JSON object the URL answered,
as a plist, or with a string telling why it could not read it.")

;;;; State

(defconst drover-budget--version 1
  "Version of the format of the file of budgets.")

(defconst drover-budget--kept '(:spend :max :reset :read :told :period)
  "What the file of budgets keeps of each.")

(defvar drover-budget--budgets (make-hash-table :test #'equal)
  "What is known of each budget, a plist by name.
:spend, :max, :reset and :read are the numbers last read, as the
source tells them; :told the thresholds told in the period ending at
:period, ascending; :failure why the source was not read the last time,
or nil; :remove the function removing its notification, or nil.")

(defvar drover-budget--loaded nil
  "Non-nil once `drover-budget--budgets' holds the budgets of the file.")

(defvar drover-budget--peers (make-hash-table :test #'equal)
  "The budgets each peer owns, as it told them last, by the peer's name.
A list of (SOURCE . ENTRY): SOURCE a plist of :name, :label and :host,
ENTRY a plist of :spend, :max, :reset, :read, :told, :period and
:failure, times on this host's clock (see drover-remote-budget.el).")

(defvar drover-budget--unheard (make-hash-table :test #'equal)
  "When each peer not connected now was last heard from, by its name.")

(defvar drover-budget-changed-hook nil
  "Hook run once the budgets this host owns changed.
Their numbers read, the thresholds told or why a source was not read:
what peers following them and phones are told (see
`drover-budget-wire' and `drover-budget-push-keys').")

(defvar drover-budget--timer nil
  "Timer reading the sources, while `drover-budget-mode' is on.")

(defun drover-budget-file ()
  "Return the file keeping what was read of budgets and told of them."
  (expand-file-name "budget.eld" drover-state-directory))

(defun drover-budget--entry (name)
  "Return what is known of the budget NAME, a plist, or nil."
  (gethash name drover-budget--budgets))

(defun drover-budget--put (name entry)
  "Note ENTRY, a plist, as what is known of the budget NAME."
  (puthash name entry drover-budget--budgets))

(defun drover-budget--load ()
  "Read the budgets of their file, once.
A file that does not read is warned of, and written anew by the next
budget read."
  (unless drover-budget--loaded
    (setq drover-budget--loaded t)
    (condition-case err
        (dolist (entry (drover-read-data (drover-budget-file) drover-budget--version :budgets))
          (when-let* (((stringp (car-safe entry)))
                      (numbers (drover-budget--decode
                                (list :spend (plist-get (cdr entry) :spend) :max (plist-get (cdr entry) :max)
                                      :resetAt (plist-get (cdr entry) :reset) :readAt (plist-get (cdr entry) :read)))))
            (drover-budget--put (car entry)
                                (append numbers
                                        (list :told (seq-filter #'numberp (ensure-list (plist-get (cdr entry) :told)))
                                              :period (let ((period (plist-get (cdr entry) :period)))
                                                        (and (numberp period) period)))))))
      (error
       (drover-warn "The budgets read do not read, and are written anew: %s"
                    (drover-error-message err))))))

(defun drover-budget--save ()
  "Write what was read of budgets and told of them to their file."
  (let ((entries nil))
    (maphash (lambda (name entry)
               (push (cons name (cl-loop for key in drover-budget--kept
                                         append (list key (plist-get entry key))))
                     entries))
             drover-budget--budgets)
    (condition-case err
        (drover-write-data (drover-budget-file) "Budgets read and the thresholds told"
                           drover-budget--version :budgets
                           (sort entries (lambda (a b) (string< (car a) (car b)))))
      (error (drover-warn "The budgets read were not saved: %s" (drover-error-message err))))))

;;;; Numbers

(defun drover-budget--decode (object)
  "Return the numbers of OBJECT, a source's `budget', as a plist, or nil.
The plist holds :spend, :max, :reset and :read; nil when OBJECT is not
a budget, as before its source read it."
  (let ((spend (plist-get object :spend))
        (max (plist-get object :max))
        (reset (plist-get object :resetAt))
        (read (plist-get object :readAt)))
    (and (numberp spend) (numberp read)
         (or (null max) (numberp max))
         (or (null reset) (numberp reset))
         (list :spend spend :max (and max (> max 0) max) :reset reset :read read))))

(defun drover-budget--current-p (entry &optional now)
  "Return non-nil when the numbers of ENTRY are of the period running at NOW.
NOW defaults to the current time, in seconds."
  (and (plist-get entry :read)
       (let ((reset (plist-get entry :reset)))
         (or (null reset) (> reset (or now (float-time)))))))

(defun drover-budget--percent (entry)
  "Return the spend of ENTRY in percent of its cap, or nil without a cap."
  (when-let* ((max (plist-get entry :max)))
    (/ (* 100.0 (plist-get entry :spend)) max)))

(defun drover-budget--over-p (entry)
  "Return non-nil when ENTRY spent its cap: its provider refuses requests."
  (when-let* ((max (plist-get entry :max)))
    (>= (plist-get entry :spend) max)))

(defun drover-budget--crossed (entry)
  "Return the thresholds the current numbers of ENTRY passed, ascending."
  (when-let* (((drover-budget--current-p entry))
              (percent (drover-budget--percent entry)))
    (sort (seq-filter (lambda (threshold) (<= threshold percent))
                      (seq-uniq drover-budget-thresholds))
          #'<)))

(defun drover-budget--dollars (amount &optional cents)
  "Return AMOUNT of US dollars as text, such as \"$4,012\".
With CENTS non-nil, with its cents, such as \"$4,012.50\"."
  (let* ((text (format (if cents "%.2f" "%.0f") amount))
         (point (or (string-search "." text) (length text)))
         (whole (substring text 0 point)))
    (while (string-match "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\(,\\|\\'\\)" whole)
      (setq whole (replace-match "\\1,\\2\\3" t nil whole)))
    (concat "$" whole (substring text point))))

(defun drover-budget--time (time &optional short)
  "Return TIME, in seconds since the epoch, as local time.
Such as \"Thu 31 Dec 16:00\", or with SHORT non-nil \"31 Dec\"."
  (format-time-string (if short "%-d %b" "%a %-d %b %H:%M") time))

(defun drover-budget--ago (time)
  "Return how long ago TIME was, in seconds since the epoch, such as \"2 h ago\"."
  (let ((seconds (max 0 (- (float-time) time))))
    (cond ((< seconds 90) "just now")
          ((< seconds 5400) (format "%d min ago" (round seconds 60)))
          ((< seconds 129600) (format "%d h ago" (round seconds 3600)))
          (t (format "%d days ago" (round seconds 86400))))))

(defun drover-budget--state (entry)
  "Return the state of the global status for ENTRY's numbers."
  (let ((percent (or (drover-budget--percent entry) 0)))
    (cond ((or (drover-budget--over-p entry) (>= percent 95)) 'alert)
          ((>= percent 80) 'waiting)
          (t 'quiet))))

(defun drover-budget--value (entry)
  "Return ENTRY's numbers as the global status shows them.
Such as \"$4,012/$5,000\", or over the cap \"over until 31 Dec\"."
  (cond ((drover-budget--over-p entry)
         (if-let* ((reset (plist-get entry :reset)))
             (concat "over until " (drover-budget--time reset t))
           "over the cap"))
        ((plist-get entry :max)
         (concat (drover-budget--dollars (plist-get entry :spend)) "/"
                 (drover-budget--dollars (plist-get entry :max))))
        (t (drover-budget--dollars (plist-get entry :spend)))))

(defun drover-budget--lines (source entry)
  "Return the lines telling ENTRY, the budget of SOURCE, for a tooltip.
A peer's budget names the peer, and when it was last heard from while
it is not connected."
  (let ((reset (plist-get entry :reset))
        (percent (drover-budget--percent entry))
        (host (plist-get source :host)))
    (delq nil
          (list (concat (plist-get source :label)
                        (and host (concat " · " (drover-host-label host)))
                        ": "
                        (drover-budget--dollars (plist-get entry :spend) t)
                        (if (plist-get entry :max)
                            (format " of %s, %d%%" (drover-budget--dollars (plist-get entry :max) t)
                                    (floor percent))
                          " spent, no cap"))
                (cond ((and (drover-budget--over-p entry) reset)
                       (concat "Over the cap until " (drover-budget--time reset)))
                      ((drover-budget--over-p entry) "Over the cap, with no reset date")
                      (reset (concat "Resets " (drover-budget--time reset))))
                (concat "Read " (drover-budget--time (plist-get entry :read)) ", "
                        (drover-budget--ago (plist-get entry :read))
                        (and host (concat " by " (drover-host-label host))))
                (when-let* ((failure (plist-get entry :failure)))
                  (concat "Not read now: " failure))
                (when-let* ((host)
                            (heard (gethash host drover-budget--unheard)))
                  (format "%s not connected, last heard from %s" (drover-host-label host)
                          (drover-budget--ago heard)))))))

;;;; The global status

(defun drover-budget--define (&optional icon)
  "Define the entry `drover-budget' of the global status: its ICON and click.
ICON defaults to `drover-budget-icon'."
  (global-status-define 'drover-budget :icon (or icon drover-budget-icon) :order 66
                        :mouse-1 #'drover-budget))

(defun drover-budget--shown ()
  "Return the budgets to show, as (SOURCE . ENTRY), the most pressing first.
Those of the sources of `drover-budget-sources' and those peers own,
whose numbers are of the running period."
  (let ((shown (seq-keep (lambda (source)
                           (when-let* ((entry (drover-budget--entry (plist-get source :name)))
                                       ((drover-budget--current-p entry)))
                             (cons source entry)))
                         drover-budget-sources)))
    (maphash (lambda (_host budgets)
               (dolist (budget budgets)
                 (when (drover-budget--current-p (cdr budget))
                   (push budget shown))))
             drover-budget--peers)
    (sort shown (lambda (a b) (> (or (drover-budget--percent (cdr a)) -1)
                                 (or (drover-budget--percent (cdr b)) -1))))))

(defun drover-budget--update ()
  "Show the budgets in the global status again, or hide them.
The entry shows the most pressing budget, in its state: alert from 95%
of the cap, waiting from 80%, quiet below; its tooltip tells each."
  (when (bound-and-true-p drover-budget-mode)
    (if-let* ((shown (drover-budget--shown)))
        (global-status-set 'drover-budget (drover-budget--value (cdar shown)) (drover-budget--state (cdar shown))
                           (drover-bound-lines
                            (concat (mapconcat (pcase-lambda (`(,source . ,entry))
                                                 (string-join (drover-budget--lines source entry) "\n"))
                                               shown "\n\n")
                                    "\nmouse-1: read again")
                            (* 6 (length shown))))
      (global-status-clear 'drover-budget))))

;;;###autoload
(defun drover-budget-over (name)
  "Return the budget NAME while it is over its cap, or nil.
Its provider refuses every request until the period ends, so an
automation can wait instead of failing.  NAME is the :name of a source
of this host or of a budget a peer owns.  The value is a plist of
:spend, :max and :reset, when the period ends, in seconds since the
epoch, or nil when the source does not tell."
  (drover-budget--load)
  (when-let* ((budget (seq-find (lambda (shown) (equal (plist-get (car shown) :name) name))
                                (drover-budget--shown)))
              (entry (cdr budget))
              ((drover-budget--over-p entry)))
    (list :spend (plist-get entry :spend) :max (plist-get entry :max) :reset (plist-get entry :reset))))

;;;; Telling

(defun drover-budget--body (entry threshold)
  "Return why ENTRY is told for passing THRESHOLD, on a line."
  (let ((numbers (concat (drover-budget--dollars (plist-get entry :spend) t) " of "
                         (drover-budget--dollars (plist-get entry :max))))
        (reset (plist-get entry :reset)))
    (if (or (>= threshold 100) (drover-budget--over-p entry))
        (concat (if reset (concat "Over the cap until " (drover-budget--time reset)) "Over the cap")
                ": " numbers)
      (concat (format "%d%% of the cap: " (floor (drover-budget--percent entry))) numbers
              (and reset (concat "; resets " (drover-budget--time reset)))))))

(defun drover-budget-notification (source entry threshold)
  "Return the notification of ENTRY, the budget of SOURCE, passing THRESHOLD.
A plist as `drover-notify-function' takes it, :session nil, with
:budget, a plist of the budget's :name, :label, :spend, :max, :reset,
:read and the :threshold passed."
  (let ((over (or (>= threshold 100) (drover-budget--over-p entry))))
    (list :key nil
          :id (concat "drover:budget:" (plist-get source :name))
          :session nil
          :status (if over 'failed 'waiting)
          :kind nil
          :title (or (drover-bound-line (plist-get source :label) 120) "Budget")
          :host nil
          :body (drover-bound-line (drover-budget--body entry threshold) 240)
          :engine nil
          :buffer nil
          :form '(drover-budget)
          :budget (append (list :name (plist-get source :name) :label (plist-get source :label))
                          (cl-loop for key in '(:spend :max :reset :read) append (list key (plist-get entry key)))
                          (list :threshold threshold)))))

(defun drover-budget--remove (name)
  "Remove the notification of the budget NAME, if one shows."
  (when-let* ((entry (drover-budget--entry name))
              (remove (plist-get entry :remove)))
    (drover-budget--put name (plist-put entry :remove nil))
    (drover-with-reporting "budget notification"
      (funcall remove))))

(defun drover-budget--tell (source threshold)
  "Tell the budget of SOURCE passed THRESHOLD, through `drover-notify-function'."
  (let ((name (plist-get source :name)))
    (drover-budget--remove name)
    (let ((remove (drover-with-reporting "budget notification"
                    (funcall drover-notify-function
                             (drover-budget-notification source (drover-budget--entry name) threshold)))))
      (drover-budget--put name (plist-put (drover-budget--entry name) :remove
                                          (and (functionp remove) remove))))))

(defun drover-budget--consider (source)
  "Tell the budget of SOURCE as it passes a threshold not told in its period.
Of the thresholds it passed since the last told, only the highest is
told.  A period begun forgets what was told; so does a spend falling
below a threshold, as when the cap rises, and the notification goes
once no threshold is passed.  Return non-nil when what was told changed."
  (let* ((name (plist-get source :name))
         (entry (drover-budget--entry name))
         (period (plist-get entry :reset))
         (told (and (equal period (plist-get entry :period)) (plist-get entry :told)))
         (crossed (drover-budget--crossed entry)))
    (when (seq-difference crossed told)
      (drover-budget--tell source (car (last crossed))))
    (unless crossed
      (drover-budget--remove name))
    (unless (and (equal crossed (plist-get entry :told)) (equal period (plist-get entry :period)))
      (let ((entry (drover-budget--entry name)))
        (drover-budget--put name (plist-put (plist-put entry :told crossed) :period period)))
      t)))

;;;; Other hosts and phones

(defun drover-budget--owned ()
  "Return this host's budgets read, as (SOURCE . ENTRY), as the sources order them."
  (drover-budget--load)
  (seq-keep (lambda (source)
              (when-let* ((name (plist-get source :name))
                          ((stringp name))
                          (entry (drover-budget--entry name))
                          ((plist-get entry :read)))
                (cons source entry)))
            drover-budget-sources))

(defun drover-budget-wire ()
  "Return the budgets this host owns as they travel to its peers, a vector.
Each an object: `n' its name, `l' its label, `sp' the spend, `mx' the
cap, `rs' when the period ends, `rd' when the numbers were read, `th'
the thresholds told in the period ending at `pe', `f' why its source
was not read the last time; false for what is not known."
  (vconcat
   (mapcar (pcase-lambda (`(,source . ,entry))
             (list :n (plist-get source :name)
                   :l (or (drover-bound-line (plist-get source :label) 120) "")
                   :sp (plist-get entry :spend)
                   :mx (or (plist-get entry :max) :false)
                   :rs (or (plist-get entry :reset) :false)
                   :rd (plist-get entry :read)
                   :th (vconcat (plist-get entry :told))
                   :pe (or (plist-get entry :period) :false)
                   :f (or (drover-bound-line (plist-get entry :failure) 200) :false)))
           (drover-budget--owned))))

(defun drover-budget-push-keys ()
  "Return the keys under which phones are told of this host's budgets.
Each (drover-budget . NAME), for the budgets this host owns."
  (mapcar (lambda (budget) (cons 'drover-budget (plist-get (car budget) :name)))
          (drover-budget--owned)))

(defun drover-budget-push-signature (name)
  "Return what a phone is told of the budget NAME passing a threshold, or nil.
The highest threshold told in the running period and that period, a
short string; nil while it passed none, so that its notification goes."
  (when-let* ((entry (drover-budget--entry name))
              ((drover-budget--current-p entry))
              (told (plist-get entry :told))
              ((equal (plist-get entry :period) (plist-get entry :reset))))
    (format "budget %s %s" (car (last told)) (plist-get entry :period))))

(defun drover-budget-push-entry (name)
  "Return the budget NAME as a push tells it, an object, or nil.
`n', `l', `sp', `mx', `rs' and `rd' as `drover-budget-wire' has them,
and `th' the highest threshold told."
  (when-let* ((source (seq-find (lambda (source) (equal (plist-get source :name) name))
                                drover-budget-sources))
              (entry (drover-budget--entry name))
              (told (plist-get entry :told)))
    (list :n name
          :l (or (drover-bound-line (plist-get source :label) 120) "")
          :sp (plist-get entry :spend)
          :mx (or (plist-get entry :max) :false)
          :rs (or (plist-get entry :reset) :false)
          :rd (plist-get entry :read)
          :th (car (last told)))))

(defun drover-budget-peer-told (host budgets)
  "Keep BUDGETS, those the peer HOST owns as it told them now, and show them.
BUDGETS is a list of (SOURCE . ENTRY), as `drover-budget--peers' holds
them.  A peer's budget is shown, never told: its owner tells it."
  (if budgets
      (puthash host budgets drover-budget--peers)
    (remhash host drover-budget--peers))
  (drover-budget--update))

(defun drover-budget-peer-heard (host heard)
  "Note when the peer HOST was last heard from, HEARD, nil while it is connected."
  (if heard
      (puthash host heard drover-budget--unheard)
    (remhash host drover-budget--unheard))
  (when (gethash host drover-budget--peers)
    (drover-budget--update)))

;;;; Reading

(defun drover-budget--parse (output)
  "Return OUTPUT, a source's answer, as a plist, or a string telling why not."
  (condition-case nil
      (let ((object (json-parse-string output :object-type 'plist :null-object nil
                                       :false-object nil :array-type 'list)))
        (if (plistp object) object "its answer is not a JSON object"))
    ((json-error wrong-type-argument) "its answer is not JSON")))

(defun drover-budget--fetch (url callback)
  "Read URL through curl, then call CALLBACK with its JSON object or why not.
See `drover-budget-fetch-function'."
  (drover-command-run
   "budget"
   (list drover-budget-curl "--silent" "--show-error" "--max-time" "10" "--noproxy" "*" url)
   (lambda (result)
     (funcall callback
              (cond ((plist-get result :failure) (plist-get result :failure))
                    ((not (eql (plist-get result :exit) 0))
                     (format "curl exited %s%s" (plist-get result :exit)
                             (if-let* ((why (drover-bound-line (plist-get result :errors) 160)))
                                 (concat ": " why)
                               "")))
                    (t (drover-budget--parse (or (plist-get result :output) ""))))))))

(defun drover-budget--take (source answer)
  "Take ANSWER, what the source SOURCE answered or why it did not.
Numbers newer than those known replace them; a source that answered no
numbers, or did not answer, leaves the last ones read.  What changed is
told through `drover-budget-changed-hook'."
  (let* ((name (plist-get source :name))
         (entry (drover-budget--entry name))
         (numbers (and (plistp answer) (drover-budget--decode (plist-get answer :budget))))
         (failure (and (stringp answer) answer))
         (changed (not (equal failure (plist-get entry :failure))))
         (saved nil))
    (drover-budget--put name (plist-put entry :failure failure))
    (when (and numbers (>= (plist-get numbers :read) (or (plist-get entry :read) 0))
               (not (equal numbers (cl-loop for key in '(:spend :max :reset :read)
                                            append (list key (plist-get entry key))))))
      (let ((entry (drover-budget--entry name)))
        (cl-loop for (key value) on numbers by #'cddr
                 do (setq entry (plist-put entry key value)))
        (drover-budget--put name entry))
      (setq saved t))
    (when (drover-budget--consider source)
      (setq saved t))
    (when saved
      (drover-budget--save))
    (when (or saved changed)
      (drover-run-hook-reporting 'drover-budget-changed-hook))
    (drover-budget--update)))

(defun drover-budget--read ()
  "Read every source of `drover-budget-sources' again, never waiting."
  (drover-budget--load)
  (dolist (source drover-budget-sources)
    (let ((name (plist-get source :name)))
      (when (and (stringp name) (stringp (plist-get source :url)))
        (drover-with-reporting "budget"
          (funcall drover-budget-fetch-function (plist-get source :url)
                   (lambda (answer)
                     (drover-with-reporting "budget"
                       ;; The sources may have changed while it was read.
                       (when-let* ((source (seq-find (lambda (source) (equal (plist-get source :name) name))
                                                     drover-budget-sources)))
                         (drover-budget--take source answer))))))))))

(defun drover-budget--tick ()
  "Read the sources, and show the budgets as time passes; from a timer."
  (drover-with-reporting "budget timer"
    (drover-budget--update)
    (drover-budget--read)))

;;;###autoload
(defun drover-budget ()
  "Tell the budgets in the echo area, and read their sources again.
What shows comes from the last reads of `drover-budget-sources'; the
global status shows the new numbers once read."
  (interactive)
  (drover-budget--load)
  (let ((shown (drover-budget--shown)))
    (drover-message "Budgets: %s" (if shown
                                      (mapconcat (pcase-lambda (`(,source . ,entry))
                                                   (string-join (drover-budget--lines source entry) "; "))
                                                 shown "\n")
                                    "none read for this period")))
  (drover-budget--read))

;;;; The mode

;;;###autoload
(define-minor-mode drover-budget-mode
  "Show the spend caps of providers in the global status, and warn before them.
The entry `drover-budget' of the global status (see
`global-status-mode') shows `drover-budget-icon' and the most pressing
budget of `drover-budget-sources' and of the peers (see
`drover-remote-mode'): the spend and the cap, or while over the cap,
until when; its tooltip tells each, with when it was read.  As a budget
of this host passes a threshold of `drover-budget-thresholds' for the
first time in its period, `drover-notify-function' tells you; a peer's
budget is its owner's to tell."
  :global t
  :group 'drover
  (when drover-budget--timer
    (cancel-timer drover-budget--timer)
    (setq drover-budget--timer nil))
  (if (not drover-budget-mode)
      (global-status-remove 'drover-budget)
    (drover-budget--load)
    (drover-budget--define)
    (drover-budget--update)
    (setq drover-budget--timer (run-at-time 0 drover-budget-interval #'drover-budget--tick))
    (when (bound-and-true-p drover-remote-mode)
      (require 'drover-remote-budget)
      (drover-remote-budget-follow-all))))

;; Package reloaders read it: turned on while on, as after drover's
;; files load anew, the mode reads the budgets anew, its entry kept.
(put 'drover-budget-mode 'restart-on-reload t)

(defun drover-budget-unload-function ()
  "Disable `drover-budget-mode' before unloading."
  (drover-budget-mode -1)
  nil)

(provide 'drover-budget)

;; Reloaded with the mode on, start its timer anew.  Provided first: the
;; mode loads `drover-remote-budget', which requires this file.
(when (bound-and-true-p drover-budget-mode)
  (drover-with-reporting "budget"
    (drover-budget-mode 1)))

;;; drover-budget.el ends here
