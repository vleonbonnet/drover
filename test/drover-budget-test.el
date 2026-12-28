;;; drover-budget-test.el --- Tests of the spend caps of providers  -*- lexical-binding: t; -*-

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

;; The budgets of `drover-budget-mode': the global status, the
;; notifications at each threshold once a period, across a restart, and
;; the last numbers kept while a source cannot be read.  The source is a
;; fake fetch answering what each test sets; notifications are recorded.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'drover-budget)

(defvar drover-budget-test--answer nil
  "What the fake source answers: a plist, or a string telling why not.")

(defvar drover-budget-test--told nil
  "The notifications told, newest first.")

(defvar drover-budget-test--removed nil
  "The ids of the notifications removed, newest first.")

(defconst drover-budget-test-source
  '(:name "gateway" :label "Test gateway" :url "http://127.0.0.1:1/status")
  "The source the tests read.")

(defmacro drover-budget-test-with (&rest body)
  "Run BODY with a fresh state, the fake source and the mode on, its timer off."
  (declare (indent 0) (debug t))
  `(drover-test-with-state
     (let ((drover-budget--budgets (make-hash-table :test #'equal))
           (drover-budget--peers (make-hash-table :test #'equal))
           (drover-budget--unheard (make-hash-table :test #'equal))
           (drover-budget--loaded nil)
           (drover-budget--timer nil)
           (drover-budget-sources (list drover-budget-test-source))
           (drover-budget-thresholds '(80 95 100))
           (drover-budget-test--answer nil)
           (drover-budget-test--told nil)
           (drover-budget-test--removed nil)
           (drover-budget-fetch-function (lambda (_url callback) (funcall callback drover-budget-test--answer)))
           (drover-notify-function (lambda (notification)
                                     (push notification drover-budget-test--told)
                                     (let ((id (plist-get notification :id)))
                                       (lambda () (push id drover-budget-test--removed)))))
           (drover-budget-mode nil))
       (unwind-protect
           (progn
             (drover-budget-mode 1)
             (cancel-timer drover-budget--timer)
             ,@body)
         (drover-budget-mode -1)))))

(defun drover-budget-test-read (spend &optional max reset read)
  "Have the source answer SPEND of MAX, resetting at RESET, read at READ, and read it.
MAX defaults to 5000, RESET to a day from now, READ to now."
  (setq drover-budget-test--answer
        (list :service "test" :budget (list :spend spend :max (or max 5000)
                                            :resetAt (or reset (+ (float-time) 86400))
                                            :readAt (or read (float-time)))))
  (drover-budget--read))

(defun drover-budget-test-shown ()
  "Return what the entry `drover-budget' of the global status shows, or nil."
  (global-status-entry 'drover-budget))

(ert-deftest drover-budget-test-over ()
  "A budget is over its cap from the cap to the end of its period, this host's or a peer's."
  (drover-budget-test-with
    (let ((reset (+ (float-time) 86400)))
      (should-not (drover-budget-over "gateway"))
      (drover-budget-test-read 4999 5000 reset)
      (should-not (drover-budget-over "gateway"))
      (drover-budget-test-read 5002.31 5000 reset)
      (should (equal (drover-budget-over "gateway") (list :spend 5002.31 :max 5000 :reset reset)))
      (should-not (drover-budget-over "other"))
      (puthash "peer" (list (cons '(:name "other" :label "Other" :host "peer")
                                  (list :spend 10 :max 10 :reset reset :read (float-time))))
               drover-budget--peers)
      (should (equal (drover-budget-over "other") (list :spend 10 :max 10 :reset reset)))
      (drover-budget-test-read 5002.31 5000 (- (float-time) 1))
      (should-not (drover-budget-over "gateway")))))

(ert-deftest drover-budget-test-thresholds-once-per-period ()
  "Each threshold is told once a period, the highest passed, and the cap says until when."
  (drover-budget-test-with
    (let ((reset (+ (float-time) 86400)))
      (drover-budget-test-read 2500 5000 reset)
      (should (equal (plist-get (drover-budget-test-shown) :value) "$2,500/$5,000"))
      (should (eq (plist-get (drover-budget-test-shown) :state) 'quiet))
      (should-not drover-budget-test--told)
      (drover-budget-test-read 4100 5000 reset)
      (should (eq (plist-get (drover-budget-test-shown) :state) 'waiting))
      (should (equal (mapcar (lambda (told) (plist-get (plist-get told :budget) :threshold)) drover-budget-test--told) '(80)))
      (let ((told (car drover-budget-test--told)))
        (should (null (plist-get told :session)))
        (should (eq (plist-get told :status) 'waiting))
        (should (equal (plist-get told :title) "Test gateway"))
        (should (string-prefix-p "82% of the cap: $4,100.00 of $5,000; resets " (plist-get told :body))))
      (drover-budget-test-read 4200 5000 reset)
      (should (length= drover-budget-test--told 1))
      ;; Past 95% and the cap between two reads: only the cap is told.
      (drover-budget-test-read 5002.31 5000 reset)
      (should (length= drover-budget-test--told 2))
      (let ((told (car drover-budget-test--told)))
        (should (eq (plist-get told :status) 'failed))
        (should (equal (plist-get told :body)
                       (concat "Over the cap until " (format-time-string "%a %-d %b %H:%M" reset)
                               ": $5,002.31 of $5,000"))))
      (should (equal drover-budget-test--removed '("drover:budget:gateway")))
      (should (equal (plist-get (drover-budget-test-shown) :value)
                     (concat "over until " (format-time-string "%-d %b" reset))))
      (should (eq (plist-get (drover-budget-test-shown) :state) 'alert))
      (should (string-search (concat "Over the cap until " (format-time-string "%a %-d %b %H:%M" reset))
                             (plist-get (drover-budget-test-shown) :help)))
      ;; A restart reads its file: what was told is not told again.
      (drover-budget-mode -1)
      (setq drover-budget--budgets (make-hash-table :test #'equal)
            drover-budget--loaded nil)
      (drover-budget-mode 1)
      (cancel-timer drover-budget--timer)
      (should (equal (plist-get (drover-budget-test-shown) :value)
                     (concat "over until " (format-time-string "%-d %b" reset))))
      (drover-budget-test-read 5010 5000 reset)
      (should (length= drover-budget-test--told 2))
      ;; The next period starts over.
      (let ((next (+ reset (* 31 86400))))
        (drover-budget-test-read 12 5000 next)
        (should (eq (plist-get (drover-budget-test-shown) :state) 'quiet))
        (drover-budget-test-read 4800 5000 next)
        (should (length= drover-budget-test--told 3))
        (should (= (plist-get (plist-get (car drover-budget-test--told) :budget) :threshold) 95))))))

(ert-deftest drover-budget-test-last-numbers-kept ()
  "A source not read leaves the last numbers and their time, and an ended period shows nothing."
  (drover-budget-test-with
    (let ((read (- (float-time) 7200))
          (reset (+ (float-time) 86400)))
      (drover-budget-test-read 4100 5000 reset read)
      (setq drover-budget-test--answer "curl exited 7: Failed to connect")
      (drover-budget--read)
      (let ((help (plist-get (drover-budget-test-shown) :help)))
        (should (equal (plist-get (drover-budget-test-shown) :value) "$4,100/$5,000"))
        (should (string-search (concat "Read " (format-time-string "%a %-d %b %H:%M" read) ", 2 h ago") help))
        (should (string-search "Not read now: curl exited 7" help)))
      ;; A source that has read nothing yet, or older numbers, changes nothing.
      (setq drover-budget-test--answer (list :budget nil))
      (drover-budget--read)
      (drover-budget-test-read 10 5000 reset (- read 60))
      (should (equal (plist-get (drover-budget-test-shown) :value) "$4,100/$5,000"))
      (should-not (string-search "Not read now" (plist-get (drover-budget-test-shown) :help)))
      ;; Numbers of a period that ended show no more, and their notification goes.
      (drover-budget-test-read 5000 5000 (- (float-time) 1) (- (float-time) 60))
      (should-not (drover-budget-test-shown))
      (should (equal drover-budget-test--removed '("drover:budget:gateway"))))))

(ert-deftest drover-budget-test-peer-shown-not-told ()
  "A peer's budget shows with its host, never told here: its owner alone tells it."
  (drover-budget-test-with
    (let ((reset (+ (float-time) 86400))
          (drover-host-labels '(("reaver" . "Reaver"))))
      (drover-budget-peer-told "reaver" (list (cons (list :name "gateway" :label "Gateway" :host "reaver")
                                                    (list :spend 4800 :max 5000 :reset reset :read (float-time)
                                                          :told '(80 95) :period reset))))
      (should (equal (plist-get (drover-budget-test-shown) :value) "$4,800/$5,000"))
      (should (eq (plist-get (drover-budget-test-shown) :state) 'alert))
      (should (string-search "Gateway · Reaver: $4,800.00 of $5,000.00, 96%" (plist-get (drover-budget-test-shown) :help)))
      (should-not drover-budget-test--told)
      ;; Its host not heard from: said so, the numbers kept.
      (drover-budget-peer-heard "reaver" (- (float-time) 600))
      (should (string-search "Reaver not connected, last heard from 10 min ago"
                             (plist-get (drover-budget-test-shown) :help)))
      ;; This host's own budget past a threshold is told; the peer's never.
      (drover-budget-test-read 4100 5000 reset)
      (should (length= drover-budget-test--told 1))
      (should (equal (plist-get (drover-budget-test-shown) :value) "$4,800/$5,000"))
      ;; What peers and phones are told: this host's own budgets alone.
      (should (equal (mapcar (lambda (budget) (list (plist-get budget :n) (plist-get budget :sp) (plist-get budget :th)))
                             (append (drover-budget-wire) nil))
                     '(("gateway" 4100 [80]))))
      (should (equal (drover-budget-push-keys) '((drover-budget . "gateway"))))
      (should (string-prefix-p "budget 80 " (drover-budget-push-signature "gateway")))
      (should (equal (plist-get (drover-budget-push-entry "gateway") :th) 80))
      (drover-budget-peer-told "reaver" nil)
      (should (equal (plist-get (drover-budget-test-shown) :value) "$4,100/$5,000")))))

(ert-deftest drover-budget-test-parse ()
  "A source's answer is taken as a JSON object, and its numbers are checked."
  (should (equal (drover-budget--parse "{\"budget\":{\"spend\":1.5,\"max\":null,\"resetAt\":null,\"readAt\":10}}")
                 '(:budget (:spend 1.5 :max nil :resetAt nil :readAt 10))))
  (should (stringp (drover-budget--parse "<html>")))
  (should (stringp (drover-budget--parse "[1]")))
  (should (equal (drover-budget--decode '(:spend 1.5 :max nil :resetAt nil :readAt 10))
                 '(:spend 1.5 :max nil :reset nil :read 10)))
  (should-not (drover-budget--decode '(:spend "1" :max 5 :resetAt 1 :readAt 10)))
  (should-not (drover-budget--decode nil))
  (should (equal (drover-budget--dollars 1234567.891 t) "$1,234,567.89"))
  (should (equal (drover-budget--dollars 999) "$999")))

(ert-deftest drover-budget-test-curl ()
  "The source is read through curl, its answer or why it failed coming back."
  (skip-unless (file-executable-p "/bin/sh"))
  (let* ((home (file-name-as-directory (make-temp-file "drover-budget" t)))
         (curl (expand-file-name "curl" home))
         (drover-budget-curl curl)
         (drover-command-shell "/bin/sh")
         (drover-command--runner nil)
         (drover-command--jobs (make-hash-table))
         (answers nil))
    (unwind-protect
        (progn
          (drover-test-write curl (concat "#!/bin/sh\n"
                                          "for a in \"$@\"; do last=$a; done\n"
                                          "case $last in */status) printf '{\"budget\":{\"spend\":1,\"max\":2,\"resetAt\":3,\"readAt\":4}}' ;;\n"
                                          "*) echo 'Failed to connect' >&2; exit 7 ;; esac\n"))
          (set-file-modes curl #o755)
          (drover-budget--fetch "http://127.0.0.1:1/status" (lambda (answer) (push answer answers)))
          (drover-budget--fetch "http://127.0.0.1:1/other" (lambda (answer) (push answer answers)))
          (should (drover-test-wait-commands))
          (should (member '(:budget (:spend 1 :max 2 :resetAt 3 :readAt 4)) answers))
          (should (member "curl exited 7: Failed to connect" answers)))
      (maphash (lambda (id _) (drover-command-cancel id)) drover-command--jobs)
      (drover-command-stop)
      (delete-directory home t))))

(defvar drover-remote-mode)

(ert-deftest drover-budget-test-loaded-anew ()
  "The file loaded anew with its mode on starts the mode again, peers' budgets too.
Those are followed by a file requiring this one."
  (drover-budget-test-with
    (let ((drover-remote-mode t)
          (before features)
          (failures nil))
      (cl-letf (((symbol-function 'drover-report-failure) (lambda (&rest failure) (push failure failures))))
        ;; Binding `features' does not reach `require'.
        (unwind-protect
            (progn
              (setq features (seq-difference features '(drover-budget drover-remote-budget)))
              (require 'drover-budget)
              (should (featurep 'drover-remote-budget)))
          (setq features (seq-union before features))))
      (should-not failures)
      (should (timerp drover-budget--timer))
      (cancel-timer drover-budget--timer))))

(provide 'drover-budget-test)
;;; drover-budget-test.el ends here
