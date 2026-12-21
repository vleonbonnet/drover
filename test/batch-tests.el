;;; batch-tests.el --- Run the tests loaded, or a shard of them, in batch  -*- lexical-binding: t; -*-

;;; Commentary:

;; The Makefile's test targets load this after the test files and call
;; `batch-tests-run', as they called `ert-run-tests-batch-and-exit'.
;;
;; Trampolines, which native compilation makes for each primitive a
;; test redefines, go to the cache BATCH_TESTS_ELN names, kept between
;; runs and shared by the Emacs of a run: ERT's own function sends them
;; to a new directory every time, so that each Emacs compiled them
;; again, in another Emacs, about half a second each.  Without it, a
;; temporary directory removed after, as ERT does.
;;
;; SELECTOR, a regexp, runs only the tests it matches; BATCH_TESTS_FILE
;; only those that file defines, not those of other test files it
;; requires; and BATCH_TESTS_SHARD, I/N, only the I-th of N shares of
;; those, I from 1: the Makefile runs a file's tests in several Emacs at
;; once so.  The shares take about as long as one another as the times
;; of an earlier run tell, read from BATCH_TESTS_TIMES, the same file
;; for every Emacs of a run: lines of a test's name and its seconds.
;; Without it, every N-th test in ERT's order.  BATCH_TESTS_TIMES_OUT
;; names a file to write the times of this run to, as such lines.
;;
;; BATCH_TESTS_LIST names a file of the tests to run, a name first on
;; each line, `#' starting a comment: the Makefile's local list.  Its
;; tests come from every file BATCH_TESTS_LOAD names, loaded here by
;; feature, so that a file another requires loads once; the first share
;; fails when the list names a test no file defines.
;; BATCH_TESTS_CPU_OUT names a file to write the processor seconds this
;; Emacs used to, once its tests ran: the local list's budget counts
;; them, which other work on the machine does not swell as it does the
;; time on the clock.

;;; Code:

(require 'ert)
(require 'seq)

(defvar batch-tests-file nil
  "The test file whose tests run, or nil for every test loaded.")

(defun batch-tests-in-file-p (test)
  "Return non-nil when TEST was defined by loading `batch-tests-file'.
That file's source or byte code."
  (when-let* ((defined (ert-test-file-name test)))
    (equal (file-name-sans-extension (file-truename defined))
           (file-name-sans-extension (file-truename batch-tests-file)))))

(defun batch-tests-times (file)
  "Return the times FILE tells, a hash table of test names to seconds.
Return nil when FILE is nil or missing."
  (when (and file (file-readable-p file))
    (let ((times (make-hash-table :test #'eq)))
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward "^\\(\\S-+\\) \\([0-9.]+\\)$" nil t)
          (puthash (intern (match-string 1)) (string-to-number (match-string 2)) times)))
      (and (> (hash-table-count times) 0) times))))

(defun batch-tests-share (names index count times)
  "Return the INDEX-th of COUNT shares of NAMES, test names, INDEX from 0.
With TIMES, a hash table of names to seconds, the shares take about as
long as one another: the longest test first goes to the share with the
least time, a test without a time counting the median.  Else every
COUNT-th name.  Each Emacs of a run computes the same shares."
  (if (not times)
      (seq-filter #'identity
                  (seq-map-indexed (lambda (name position) (and (= (% position count) index) name))
                                   names))
    (let* ((known (sort (delq nil (mapcar (lambda (name) (gethash name times)) names)) #'<))
           (median (if known (nth (/ (length known) 2) known) 0))
           (loads (make-vector count 0))
           (weighted (sort (mapcar (lambda (name) (cons name (gethash name times median))) names)
                           (lambda (a b)
                             (or (> (cdr a) (cdr b))
                                 (and (= (cdr a) (cdr b))
                                      (string< (car a) (car b)))))))
           (share nil))
      (dolist (entry weighted)
        (let ((least 0))
          (dotimes (i count)
            (when (< (aref loads i) (aref loads least))
              (setq least i)))
          (aset loads least (+ (aref loads least) (cdr entry)))
          (when (= least index)
            (push (car entry) share))))
      (sort share #'string<))))

(defun batch-tests-list (file)
  "Return the names of the tests FILE lists, symbols, in its order.
A name is the first word of a line; `#' starts a comment."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((names nil))
      (while (not (eobp))
        (when (looking-at "[ \t]*\\([^#[:space:]]+\\)")
          (push (intern (match-string 1)) names))
        (forward-line 1))
      (nreverse names))))

(defun batch-tests-load (files)
  "Load FILES, test files, each by the feature it provides.
A file another requires thus loads once, as it does alone."
  (dolist (file files)
    (require (intern (file-name-base file)) (expand-file-name file))))

(defun batch-tests-selector ()
  "Return the selector of the tests to run.
SELECTOR, a regexp, selects some tests; BATCH_TESTS_FILE those a file
defined, not those of the test files it requires; BATCH_TESTS_LIST
those a file lists; BATCH_TESTS_SHARD a share of these.  The first
share exits when that list names a test no file defines."
  (let* ((regexp (getenv "SELECTOR"))
         (file (getenv "BATCH_TESTS_FILE"))
         (list (getenv "BATCH_TESTS_LIST"))
         (selector (if (member regexp '(nil "")) t regexp))
         (selector (if (member file '(nil ""))
                       selector
                     (setq batch-tests-file file)
                     `(and ,selector (satisfies batch-tests-in-file-p))))
         (shard (getenv "BATCH_TESTS_SHARD"))
         (sharded (and shard (string-match "\\`\\([0-9]+\\)/\\([0-9]+\\)\\'" shard)))
         (index (if sharded (1- (string-to-number (match-string 1 shard))) 0))
         (count (and sharded (string-to-number (match-string 2 shard))))
         (selector (if (member list '(nil ""))
                       selector
                     (let* ((names (batch-tests-list list))
                            (unknown (seq-remove #'ert-test-boundp names)))
                       (when (and unknown (= index 0))
                         (message "%s names tests no file defines: remove them from it\n  %s"
                                  list (mapconcat #'symbol-name unknown "\n  "))
                         (kill-emacs 1))
                       ;; `member' first: it ignores the tests selected before it.
                       `(and (member ,@(seq-filter #'ert-test-boundp names)) ,selector)))))
    (if (not sharded)
        selector
      (cons 'member
            (batch-tests-share (mapcar #'ert-test-name (ert-select-tests selector t))
                               index count
                               (batch-tests-times (getenv "BATCH_TESTS_TIMES")))))))

(defun batch-tests-write-times (stats file)
  "Write to FILE the time each test of STATS, the results of a run, took."
  (with-temp-file file
    (seq-mapn (lambda (test result)
                (when result
                  (insert (format "%s %.3f\n" (ert-test-name test)
                                  (ert-test-result-duration result)))))
              (ert--stats-tests stats)
              (ert--stats-test-results stats))))

(defvar batch-tests-check-functions nil
  "Functions called once the tests ran, each returning what went wrong, or nil.
What one returns, a string, is printed, and fails the run as an
unexpected result does: for what no test's assertion sees, as a request
a timer sent between two tests.")

(defun batch-tests-checks ()
  "Run `batch-tests-check-functions', print what they found, and return it."
  (let ((found (seq-keep (lambda (function)
                           (condition-case err
                               (funcall function)
                             (error (format "%s failed: %s" function (error-message-string err)))))
                         batch-tests-check-functions)))
    (dolist (text found)
      (message "\n%s" text))
    found))

(defun batch-tests-run ()
  "Run the tests `batch-tests-selector' selects, and exit.
The exit status is 0 when every result was as expected and no function
of `batch-tests-check-functions' found anything wrong, 1 when one did or
a result was not as expected, and 2 when running the tests failed."
  (unless noninteractive
    (user-error "This function is only for use in batch mode"))
  (let* ((cache (getenv "BATCH_TESTS_ELN"))
         (eln (and (featurep 'native-compile)
                   (if (member cache '(nil ""))
                       (make-temp-file "test-nativecomp-cache-" t)
                     (make-directory cache t)
                     cache)))
         (temporary (and eln (not (equal eln cache))))
         (times (getenv "BATCH_TESTS_TIMES_OUT"))
         (load (getenv "BATCH_TESTS_LOAD"))
         (processor (getenv "BATCH_TESTS_CPU_OUT")))
    (when eln
      (startup-redirect-eln-cache eln))
    ;; As ERT: better crash loudly than recover from undefined behavior.
    (setq attempt-stack-overflow-recovery nil
          attempt-orderly-shutdown-on-fatal-signal nil)
    ;; Kills stay in the kill ring.  On Windows a batch Emacs writes the
    ;; system's clipboard, the user's, and another batch Emacs owning it,
    ;; which never reads its window messages, holds that write 5 s.
    (setq interprogram-cut-function nil
          interprogram-paste-function nil)
    (unwind-protect
        (let ((stats (progn
                       (unless (member load '(nil ""))
                         (batch-tests-load (split-string load)))
                       (ert-run-tests-batch (batch-tests-selector)))))
          (unless (member times '(nil ""))
            (batch-tests-write-times stats times))
          (unless (member processor '(nil ""))
            (with-temp-file processor
              (insert (format "%.3f\n" (float-time (get-internal-run-time))))))
          (when temporary
            (ignore-errors (delete-directory eln t)))
          (let ((found (batch-tests-checks)))
            (kill-emacs (if (and (zerop (ert-stats-completed-unexpected stats)) (null found)) 0 1))))
      (unwind-protect
          (progn
            (message "Error running tests")
            (backtrace))
        (when temporary
          (ignore-errors (delete-directory eln t)))
        (kill-emacs 2)))))

(provide 'batch-tests)
;;; batch-tests.el ends here
