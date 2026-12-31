;;; drover-items-test.el --- Tests for the lists of items of sessions  -*- lexical-binding: t; -*-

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

;; The lists of items of `drover-items' on the fake backend: kept in
;; their file across a restart, given and read through the tools of
;; `drover-anvil', their links checked, the statuses of headings and
;; the sessions serving them, which a session's row
;; tells; the side list, shown and hidden, the session it follows, its
;; lines and details, where items go, and the prompt applying the
;; choices, through the queue of scheduled prompts, as a hand-off's.
;; Org files are temporary, places read with `org-refile-get-location'
;; answered by the tests.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
;; Their fixtures: the caller of the tools, a session taking prompts.
(require 'drover-anvil-test)
(require 'drover-handoff-test)
(require 'drover-items)
(require 'drover-keys)
(require 'drover-attention)
(require 'drover-prompt)
(require 'drover-remote-fanout)
(require 'drover-review)
(require 'drover-wrap-up)

;;;; Fixtures

(defconst drover-items-test-org
  "* Projects
** Drover
:PROPERTIES:
:ID: PLACE-DROVER
:END:
** Notes
* Items
** TODO Fix the cache key
:PROPERTIES:
:ID: H-TODO
:END:
** STARTED Port the parser
:PROPERTIES:
:ID: H-STARTED
:END:
** WAITING Hear from the vendor
:PROPERTIES:
:ID: H-WAITING
:END:
** TODO Rotate the keys
SCHEDULED: <2026-12-01 Tue>
:PROPERTIES:
:ID: H-SCHEDULED
:END:
** WAITING Renew the domain
SCHEDULED: <2026-12-02 Wed>
:PROPERTIES:
:ID: H-BLOCKED-SCHEDULED
:END:
** DONE Ship the fix
:PROPERTIES:
:ID: H-DONE
:END:
** CANCELED Drop the cache
:PROPERTIES:
:ID: H-CANCELED
:END:
** A note without a keyword
:PROPERTIES:
:ID: H-NONE
:END:
"
  "An Org file of places and of the headings of items, in every state.")

(defmacro drover-items-test-with-org (&rest body)
  "Run BODY visiting a fresh Org file of `drover-items-test-org', `file'.
The agenda and the ID locations are the test's, holding that file alone
\\(see `drover-test-know-org'); the keywords those of the fixture: TODO,
STARTED and WAITING, then DONE and CANCELED."
  (declare (indent 0) (debug t))
  `(let* ((directory (file-name-as-directory (make-temp-file "drover-items-org" t)))
          (file (expand-file-name "work.org" directory))
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil)
          (org-id-track-globally t)
          (org-id-locations-file (expand-file-name "id-locations" directory))
          (org-agenda-files nil)
          (org-refile-targets '((org-agenda-files :maxlevel . 3)))
          (org-refile-history nil)
          (drover-handoff-place-history nil)
          (drover-handoff-places nil)
          (org-todo-keywords '((sequence "TODO" "STARTED" "WAITING" "|" "DONE" "CANCELED")))
          (drover-task--infos (make-hash-table :test #'equal))
          (drover-task--noted (make-hash-table :test #'equal))
          (drover-task--links (make-hash-table :test #'equal))
          (drover-items--table nil))
     (unwind-protect
         (progn
           (drover-test-write file drover-items-test-org)
           (with-current-buffer (find-file-noselect file)
             (org-mode))
           (drover-test-know-org file)
           ,@body)
       (when-let* ((buffer (find-buffer-visiting file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory directory t))))

(defmacro drover-items-test-with-tools (&rest body)
  "Run BODY with the tools called by the fake session me, and the Org fixture.
me runs in `directory', its conversation conv-me; other is a session
drover knows, of conversation conv-other."
  (declare (indent 0) (debug t))
  `(drover-items-test-with-org
     (drover-anvil-test-with (list (drover-test-session "me" :engine 'fake :engine-id "conv-me"
                                                        :directory directory :status 'working)
                                   (drover-test-session "other" :engine 'fake :engine-id "conv-other"))
                             "me"
                             ,@body)))

(defun drover-items-test-set (items &rest arguments)
  "Return the answer of drover-session-items-set given ITEMS and ARGUMENTS.
ITEMS is a list of alists, as JSON objects arrive."
  (drover-anvil-test-json (apply #'drover-anvil--tool-items-set (vconcat items) arguments)))

(defun drover-items-test-refusal (items &rest arguments)
  "Return why drover-session-items-set given ITEMS and ARGUMENTS is refused."
  (cadr (should-error (apply #'drover-anvil--tool-items-set (vconcat items) arguments))))

(defun drover-items-test-items (answer)
  "Return the items of ANSWER, of a tool, by number, as (ID . ITEM)."
  (mapcar (lambda (item) (cons (alist-get 'id item) item)) (alist-get 'items answer)))

;;;; The list kept

(ert-deftest drover-items-test-survives-a-restart ()
  "The list is written as it changes: read again from its file, it holds the same items."
  (drover-items-test-with-tools
    (drover-items-test-set '(((title . "Fix the cache key") (status . "open") (link . "[[id:H-TODO][the fix]]")
                              (next . "Measure the hit rate") (note . "Seen on Core\nand on Reaver"))
                             ((title . "Decide the retry policy") (status . "decided"))))
    (let* ((key (drover-items--key (drover-index-session '(fake . "me"))))
           (before (copy-tree (drover-items--list key))))
      (should (file-exists-p (drover-items-file)))
      ;; Emacs ends, and starts again.
      (setq drover-items--table nil)
      (let ((after (drover-items--list key)))
        (should (equal (plist-get after :items) (plist-get before :items)))
        (should (equal (mapcar (lambda (item) (plist-get item :id)) (plist-get after :items)) '(1 2)))
        (should (equal (plist-get (car (plist-get after :items)) :note) "Seen on Core\nand on Reaver"))
        (should (equal (plist-get (car (plist-get after :items)) :link) '("id:H-TODO" . "the fix")))
        ;; No review of it waits.
        (should-not (plist-member after :asked)))
      ;; Another file read, as another version left it: what is not an item is left out,
      ;; and what an agent proposed of where one goes: it stays.  A review an older drover
      ;; kept as asked is left out too, its list read all the same.
      (drover-write-data (drover-items-file) "Lists" drover-items--version :lists
                         (list (list :key key :next 3 :updated 1.0 :asked 5.0 :title "Me"
                                     :items (list (list :id 1 :title "Kept" :status 'open :proposal 'session)
                                                  (list :id 2 :title "Broken" :status 'unknown)))))
      (setq drover-items--table nil)
      (let ((items (plist-get (drover-items--list key) :items)))
        (should (equal (mapcar (lambda (item) (plist-get item :title)) items) '("Kept")))
        (should-not (plist-member (drover-items--list key) :asked))
        (should-not (plist-member (car items) :proposal))
        (should (eq (drover-items-goes (car items)) 'keep))))))

(ert-deftest drover-items-test-unreadable-file ()
  "A file that does not read is told of, and never written over."
  (drover-items-test-with-tools
    (make-directory drover-state-directory t)
    (with-temp-file (drover-items-file) (insert "(:version 99 :lists nil)"))
    (let ((warnings nil))
      (cl-letf (((symbol-function 'drover-warn)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) warnings))))
        (should (string-match-p "did not read: not writing over it"
                                (drover-items-test-refusal '(((title . "A") (status . "open"))))))
        (should (string-match-p "not read" (car (last warnings))))))
    (should (equal (with-temp-buffer (insert-file-contents (drover-items-file)) (buffer-string))
                   "(:version 99 :lists nil)"))))

;;;; Lists of any length, kept as long as their sessions

;; A list held 100 items at most, and 200 lists were kept, those changed
;; last.  An agent given more than 100 items merged some to fit, and the
;; user lost items unsaid.  Nothing counts items nor lists any more: a
;; list goes with its session, deleted, or archived for
;; `drover-items-archived-days' days.

(defun drover-items-test-many (from to)
  "Return items numbered FROM to TO as an agent gives them, in every status."
  (mapcar (lambda (number)
            `((title . ,(format "Item %d" number))
              (status . ,(nth (mod number 5) '("open" "blocked" "scheduled" "done" "decided")))
              (next . ,(format "Step %d" number))
              (note . ,(format "Note %d\nsecond line" number))))
          (number-sequence from to)))

(defun drover-items-test-kept-keys ()
  "Return the keys of the lists kept, as their file holds them, sorted by identifier."
  (setq drover-items--table nil)
  (sort (hash-table-keys (drover-items--table-lists (drover-items-load)))
        :key (lambda (key) (format "%s" (cdr key)))))

(ert-deftest drover-items-test-hundreds-of-items ()
  "A list holds as many items as it is given: each is kept, through the tool, the file and a restart."
  (drover-items-test-with-tools
    (let ((answer (drover-items-test-set (drover-items-test-many 1 350))))
      (should (equal (alist-get 'outcome answer) "kept"))
      (should (equal (alist-get 'count answer) 350))
      (should (equal (mapcar (lambda (item) (alist-get 'id item)) (alist-get 'items answer))
                     (number-sequence 1 350)))
      ;; The table is cut for printing, never the list: the answer tells how many items it leaves out.
      (let ((rows (nthcdr 2 (split-string (alist-get 'table answer) "\n")))
            (left (alist-get 'table_left_out answer)))
        (should (and (natnump left) (> left 0)))
        (should (equal (car (last rows)) (format "| … | | %d more items, left out of this table | |" left)))
        (should (= (+ (1- (length rows)) left) 350))
        (should (<= (length (alist-get 'table answer)) drover-items-table-limit))))
    ;; More, and one updated: nothing done or decided makes room.
    (let* ((answer (drover-items-test-set (cons '((id . 4) (title . "Item 4, again") (status . "done"))
                                                (drover-items-test-many 351 500))))
           (items (alist-get 'items answer)))
      (should (equal (alist-get 'count answer) 500))
      (should (equal (mapcar (lambda (item) (alist-get 'id item)) items) (number-sequence 1 500)))
      (should (equal (alist-get 'title (nth 3 items)) "Item 4, again"))
      (should (equal (alist-get 'title (nth 499 items)) "Item 500"))
      (should (= (seq-count (lambda (item) (member (alist-get 'status item) '("done" "decided"))) items) 200)))
    ;; The tool that reads tells every item.
    (let ((answer (drover-anvil-test-json (drover-anvil--tool-items))))
      (should (equal (alist-get 'count answer) 500))
      (should (length= (alist-get 'items answer) 500))
      (should (equal (alist-get 'note (nth 249 (alist-get 'items answer))) "Note 250\nsecond line")))
    ;; The file holds them all: Emacs ends, drover starts again and reads it.
    (let* ((key (drover-items--key (drover-index-session '(fake . "me"))))
           (before (copy-tree (plist-get (drover-items--list key) :items))))
      (should (length= before 500))
      (setq drover-items--table nil)
      (drover-items-restore)
      (should (equal (plist-get (drover-items--list key) :items) before))
      ;; And the list read again takes more.
      (let ((answer (drover-items-test-set '(((title . "One more") (status . "open"))))))
        (should (equal (alist-get 'count answer) 501))
        (should (equal (alist-get 'id (car (last (alist-get 'items answer)))) 501)))
      (setq drover-items--table nil)
      (should (length= (plist-get (drover-items--list key) :items) 501)))
    ;; A short list has a whole table: nothing tells of items left out.
    (let ((answer (drover-items-test-set '(((title . "Alone") (status . "open"))) "fake/other")))
      (should (equal (alist-get 'count answer) 1))
      (should-not (assq 'table_left_out answer)))))

(ert-deftest drover-items-test-every-list-kept ()
  "No list goes for the number of lists kept, nor for a session drover does not find."
  (drover-items-test-with-tools
    (make-directory drover-state-directory t)
    (drover-write-data (drover-items-file) "Lists" drover-items--version :lists
                       (mapcar (lambda (number)
                                 (list :key (cons 'fake (format "conv-%d" number)) :next 2 :updated (float number)
                                       :title (format "Session %d" number)
                                       :items (list (list :id 1 :title (format "Item of %d" number) :status 'open))))
                               (number-sequence 1 450)))
    (should (length= (drover-items-test-kept-keys) 450))
    ;; A list changing writes the file: every list is in it still.
    (drover-items-test-set '(((title . "Mine") (status . "open"))))
    (should (length= (drover-items-test-kept-keys) 451))
    ;; Their conversations are closed, and no backend told of them: years later, they are kept.
    (should-not (drover-items-sweep (+ (float-time) (* 1000 86400.0))))
    (should (length= (drover-items-test-kept-keys) 451))))

(defun drover-items-test-give (id updated)
  "Give the conversation conv-ID a list of one item, changed last at UPDATED; return its key."
  (let* ((session (drover-test-session id :engine 'fake :engine-id (concat "conv-" id)))
         (key (drover-items--key session)))
    (drover-items-set session (list (list :title (concat "Item of " id) :status 'open)))
    (let ((lists (drover-items--table-lists (drover-items-load))))
      (puthash key (plist-put (gethash key lists) :updated updated) lists))
    (drover-items--save)
    key))

(ert-deftest drover-items-test-let-go-archived ()
  "A list goes once its session has been archived for `drover-items-archived-days' days, and not before."
  (drover-items-test-with-tools
    (let* ((now (float-time))
           (day 86400.0)
           (long-ago (- now (* 120 day)))
           (changed nil)
           (messages nil)
           (drover-items-changed-hook (list (lambda (key) (push key changed))))
           (archived (lambda (id time &rest properties)
                       (apply #'drover-test-session id :engine 'fake :engine-id (concat "conv-" id)
                              :archived time properties))))
      (dolist (id '("me" "old" "recent" "untimed" "own" "unknown"))
        (drover-items-test-give id long-ago))
      ;; Changed ten days ago, its session archived long before.
      (drover-items-test-give "changed" (- now (* 10 day)))
      (setq drover-test-sessions
            (list (drover-test-session "me" :engine 'fake :engine-id "conv-me" :directory directory)
                  (funcall archived "old" (- now (* 100 day)))
                  (funcall archived "recent" (- now (* 30 day)))
                  (funcall archived "changed" (- now (* 100 day)))
                  ;; Archived, its backend not telling when.
                  (funcall archived "untimed" t)))
      ;; One drover archived itself, which no backend follows any more.
      (drover--archive-put '(fake . "conv-own") (list :time (- now (* 100 day)) :backend 'fake :title "Session own"))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (setq changed nil)
      (cl-letf (((symbol-function 'drover-message)
                 (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) messages))))
        ;; Told to keep them for good, drover lets none go.
        (let ((drover-items-archived-days nil))
          (should-not (drover-items-sweep now)))
        (should (length= (drover-items-test-kept-keys) 7))
        ;; Archived 100 days ago, by its backend or by drover: gone.  Archived 30 days ago, live,
        ;; not found, or its list changed since: kept.
        (should (equal (sort (drover-items-sweep now) :key #'cdr)
                       '((fake . "conv-old") (fake . "conv-own"))))
        (should (equal (sort (copy-sequence changed) :key #'cdr) '((fake . "conv-old") (fake . "conv-own"))))
        (should (length= messages 1))
        (should (string-match-p "\\`Let go the lists of items of Session o[a-z]+, Session o[a-z]+: archived for 90 days\\'"
                                (car messages)))
        ;; The file holds the others, as an Emacs starting reads it.
        (should (equal (drover-items-test-kept-keys)
                       '((fake . "conv-changed") (fake . "conv-me") (fake . "conv-recent")
                         (fake . "conv-unknown") (fake . "conv-untimed"))))
        ;; A session archived at a time unknown counts from the look that first found it so.
        (should (equal (plist-get (drover-items--list '(fake . "conv-untimed")) :archived-seen) now))
        (should-not (plist-get (drover-items--list '(fake . "conv-recent")) :archived-seen))
        ;; Nothing more goes the day before the 90th, of the session archived 30 days ago.
        (should-not (drover-items-sweep (+ now (* 59 day))))
        ;; Sixty-one days later it does; the list changed ten days ago has twenty days left.
        (should (equal (drover-items-sweep (+ now (* 61 day))) '((fake . "conv-recent"))))
        (should-not (drover-items-sweep (+ now (* 79 day))))
        (should (equal (drover-items-sweep (+ now (* 81 day))) '((fake . "conv-changed"))))
        ;; The session of unknown time, restored then archived again: its days start again.
        (setq drover-test-sessions
              (list (car drover-test-sessions)
                    (drover-test-session "untimed" :engine 'fake :engine-id "conv-untimed")))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (should-not (drover-items-sweep (+ now (* 91 day))))
        (should-not (plist-get (drover-items--list '(fake . "conv-untimed")) :archived-seen))
        (setq drover-test-sessions (list (car drover-test-sessions) (funcall archived "untimed" t)))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (should-not (drover-items-sweep (+ now (* 100 day))))
        (should-not (drover-items-sweep (+ now (* 189 day))))
        (should (equal (drover-items-sweep (+ now (* 191 day))) '((fake . "conv-untimed"))))
        ;; The live session's list and the one of a conversation not found are there for good.
        (should-not (drover-items-sweep (+ now (* 5000 day))))
        (should (equal (drover-items-test-kept-keys) '((fake . "conv-me") (fake . "conv-unknown"))))
        ;; A shorter time is the user's to choose.
        (setq drover-test-sessions (list (funcall archived "me" (- now day))))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (let ((drover-items-archived-days 0))
          (should (equal (drover-items-sweep now) '((fake . "conv-me")))))))))

(ert-deftest drover-items-test-let-go-looked-for ()
  "The look for the lists to let go fetches the archived sessions first, and waits for them."
  (drover-items-test-with-tools
    (let* ((now (float-time))
           (pending nil)
           (fetched nil)
           (drover-items--sweep-waiting nil))
      (unwind-protect
          (cl-letf (((symbol-function 'drover-keep-fetched) (lambda (kinds &optional age) (push (list kinds age) fetched)))
                    ((symbol-function 'drover-fetch-pending-p) (lambda (&optional _within) pending))
                    ((symbol-function 'drover-message) #'ignore))
            ;; No list, then the list of a live session alone: nothing is fetched.
            (drover-items--sweep-look)
            (drover-items-test-give "me" (- now (* 120 86400.0)))
            (drover-items--sweep-look)
            (should-not fetched)
            (should-not drover-items--sweep-waiting)
            ;; A list whose conversation no live session shows: the archived sessions are asked for.
            (drover-items-test-give "old" (- now (* 120 86400.0)))
            (setq pending t)
            (drover-items--sweep-look)
            (should (equal fetched (list (list '(archived) drover-items-archived-fetch-age))))
            (should (timerp drover-items--sweep-waiting))
            (should (drover-items--list '(fake . "conv-old")))
            ;; They arrive: its session was archived long ago.
            (setq drover-test-sessions
                  (append drover-test-sessions
                          (list (drover-test-session "old" :engine 'fake :engine-id "conv-old"
                                                     :archived (- now (* 100 86400.0))))))
            (drover-backend-changed 'fake)
            (drover-changed-now)
            (setq pending nil)
            (should (drover-items-test-until (lambda () (null (drover-items--list '(fake . "conv-old")))) 10))
            (should-not drover-items--sweep-waiting)
            (should (drover-items--list '(fake . "conv-me"))))
        (when (timerp drover-items--sweep-waiting)
          (cancel-timer drover-items--sweep-waiting))))))

(ert-deftest drover-items-test-let-go-deleted ()
  "A list goes with its session deleted for good, by drover or by something a backend tells of."
  (drover-items-test-with-tools
    (let* ((changed nil)
           (drover-items-changed-hook (list (lambda (key) (push key changed)))))
      (drover-items-test-set (drover-items-test-many 1 120))
      (drover-items-test-set '(((title . "Theirs") (status . "open"))) "fake/other")
      (drover-items-test-give "third" (float-time))
      (should (equal (drover-items-test-kept-keys) '((fake . "conv-me") (fake . "conv-other") (fake . "conv-third"))))
      (setq changed nil)
      ;; Drover deletes a session: its list goes, in the file too, and the others stay.
      (drover-delete-session (drover-index-session '(fake . "other")))
      (should (equal (assq :delete drover-test-calls) '(:delete "other")))
      (should (equal changed '((fake . "conv-other"))))
      (should-not (drover-items--list '(fake . "conv-other")))
      (should (equal (drover-items-test-kept-keys) '((fake . "conv-me") (fake . "conv-third"))))
      (should (length= (plist-get (drover-items--list '(fake . "conv-me")) :items) 120))
      ;; A backend tells that something else deleted a conversation, one no session shows.
      (drover-note-deleted '(fake . "conv-third"))
      (should (equal (drover-items-test-kept-keys) '((fake . "conv-me"))))
      ;; One without a list, or told twice, changes nothing; nor does a session of another host.
      (setq changed nil)
      (drover-note-deleted '(fake . "conv-third"))
      (drover-note-deleted '(fake . "conv-nobody"))
      (drover-note-deleted '(remote:core . (fake . "conv-me")))
      (should-not changed)
      (should (equal (drover-items-test-kept-keys) '((fake . "conv-me")))))))

;;;; The tools

(ert-deftest drover-items-test-add-update-keep ()
  "Items given are added, numbered; those given an id updated; those not given stay."
  (drover-items-test-with-tools
    (let ((answer (drover-items-test-set '(((title . "First") (status . "open"))
                                           ((title . "Second") (status . "blocked") (next . "Ask"))))))
      (should (equal (alist-get 'outcome answer) "kept"))
      (should (equal (alist-get 'key answer) "fake/me"))
      (should (equal (mapcar #'car (drover-items-test-items answer)) '(1 2)))
      ;; Every item stays in its session until the user says otherwise.
      (dolist (item (alist-get 'items answer))
        (should (equal (alist-get 'goes item) "keep"))
        (should (equal (alist-get 'chosen_by item) "default")))
      (should (equal (alist-get 'status (alist-get 2 (drover-items-test-items answer))) "blocked")))
    ;; Where the user said one goes is told, a subagent as such.
    (let ((list (drover-items-list-of (drover-index-session '(fake . "me")))))
      (setf (plist-get (nth 1 (plist-get list :items)) :goes) 'subagent))
    (let ((second (alist-get 2 (drover-items-test-items (drover-anvil-test-json (drover-anvil--tool-items))))))
      (should (equal (alist-get 'goes second) "subagent"))
      (should (equal (alist-get 'chosen_by second) "user")))
    ;; One updated, one added; the first, not given, stays.
    (let ((answer (drover-items-test-set '(((id . 2) (title . "Second, sharper") (status . "open") (next . ""))
                                           ((title . "Third") (status . "scheduled"))))))
      (let ((items (drover-items-test-items answer)))
        (should (equal (mapcar #'car items) '(1 2 3)))
        (should (equal (alist-get 'title (alist-get 1 items)) "First"))
        (should (equal (alist-get 'title (alist-get 2 items)) "Second, sharper"))
        (should (equal (alist-get 'status (alist-get 2 items)) "open"))
        ;; An empty field clears it; one not given stays.
        (should-not (alist-get 'next (alist-get 2 items)))
        (should (equal (alist-get 'goes (alist-get 2 items)) "subagent"))))
    ;; The items as an array in a string, as some clients send them.
    (should (equal (mapcar #'car (drover-items-test-items
                                  (drover-anvil-test-json
                                   (drover-anvil--tool-items-set "[{\"title\": \"Fourth\", \"status\": \"done\"}]"
                                                                 nil :json-false))))
                   '(1 2 3 4)))
    ;; Read back, as the list is kept.
    (let ((answer (drover-anvil-test-json (drover-anvil--tool-items))))
      (should (equal (mapcar #'car (drover-items-test-items answer)) '(1 2 3 4)))
      (should (equal (alist-get 'goes (alist-get 4 (drover-items-test-items answer))) "none")))
    ;; Another session's, by its key, has none.
    (should (equal (alist-get 'count (drover-anvil-test-json (drover-anvil--tool-items "fake/other"))) 0))))

(ert-deftest drover-items-test-refused-items ()
  "A malformed item is refused, named; nothing of the call is kept."
  (drover-items-test-with-tools
    (drover-items-test-set '(((title . "First") (status . "open"))))
    (let ((why (drover-items-test-refusal '(((title . "No status"))
                                            ((title . "Odd") (status . "started"))
                                            ((title . "Unknown") (status . "open") (priority . "high"))
                                            ((id . 9) (title . "Gone") (status . "open"))
                                            ;; An agent says nothing of where an item goes.
                                            ((title . "Where") (status . "open") (proposal . "session"))
                                            ((status . "open"))
                                            "not an object"))))
      (should (string-prefix-p "Nothing kept: " why))
      (dolist (told '("#1 \"No status\" has no status: one of open, blocked, scheduled, done, decided"
                      "#2 \"Odd\" has the status started"
                      "#3 \"Unknown\" has no field priority"
                      "#4 \"Gone\" updates item 9, which the list does not hold"
                      "#5 \"Where\" has no field proposal: an item has title, status, link, next, note, heading, session, id"
                      "#6 has no title"
                      "#7 is not an object"))
        (should (string-search told why))))
    (should (equal (mapcar #'car (drover-items-test-items (drover-anvil-test-json (drover-anvil--tool-items))))
                   '(1)))))

(ert-deftest drover-items-test-links-asked-of-the-engine ()
  "A link to a conversation of this host drover does not list is asked of its engine before it is refused.
Drover lists the newest of OpenCode's sessions alone: its service keeps
the others, archived ones too, and finds them by identifier."
  (drover-items-test-with-tools
    (drover-test-with-engines
      (let ((asked nil))
        (drover-test-register-engine
         'opencode :directory (lambda (id then else)
                                (push id asked)
                                (if (equal id "ses_old")
                                    (funcall then "/work/")
                                  (funcall else (format "No OpenCode session %s: Not found (HTTP 404)" id)))))
        (let ((why (drover-items-test-refusal
                    '(((title . "Old") (status . "open") (link . "agent-session:opencode/ses_old"))
                      ((title . "None") (status . "open") (link . "[[agent-session:opencode/ses_none][gone]]"))
                      ((title . "Elsewhere") (status . "open") (link . "agent-session://farhost/opencode/ses_far"))))))
          (should (string-search "#2 \"None\" link agent-session:opencode/ses_none names a session drover does not know: No OpenCode session ses_none: Not found (HTTP 404)" why))
          ;; Another host's conversation, of no peer, is not asked of this host's engine.
          (should (string-search "#3 \"Elsewhere\" link agent-session://farhost/opencode/ses_far names a session drover does not know" why))
          (should-not (string-search "#1" why))
          (should (equal (sort asked #'string<) '("ses_none" "ses_old"))))
        ;; Known to its engine, it is kept.
        (setq asked nil)
        (let ((items (drover-items-test-items
                      (drover-items-test-set '(((title . "Old") (status . "open") (link . "agent-session:opencode/ses_old")))))))
          (should (equal asked '("ses_old")))
          (should (equal (alist-get 'link (alist-get 1 items)) "[[agent-session:opencode/ses_old]]")))
        ;; The service answers later, as OpenCode's does: the check waits for it, Emacs not.
        (drover-test-register-engine
         'opencode :directory (lambda (id _then else)
                                (run-at-time 0.01 nil else (format "No OpenCode session %s" id))))
        (let ((checked nil))
          (drover-items-check (drover-index-session '(fake . "me"))
                              '((:index 1 :title "Later" :status "open" :link "agent-session:opencode/ses_later"))
                              (lambda (result) (setq checked result)))
          (should-not checked)
          (with-timeout (5 (error "Not checked in time"))
            (while (not checked) (accept-process-output nil 0.01)))
          (should (equal (cdr checked)
                         '("#1 \"Later\" link agent-session:opencode/ses_later names a session drover does not know: No OpenCode session ses_later"))))))))

(ert-deftest drover-items-test-links ()
  "A link that cannot be what it says is refused, each item named; web links and none pass."
  (drover-items-test-with-tools
    (drover-test-write (expand-file-name "notes.txt" directory) "Notes")
    ;; With no file to search for a missing heading, the answer comes at once.
    (let* ((org-agenda-files nil)
           (org-id-files nil)
           (why (drover-items-test-refusal
                '(((title . "Missing heading") (status . "open") (link . "[[id:NO-SUCH-ID][gone]]"))
                  ((title . "Unknown session") (status . "open") (link . "agent-session:fake/conv-nobody"))
                  ((title . "Missing file") (status . "open") (link . "[[file:no-such-file.org][plan]]"))
                  ((title . "Made up") (status . "open") (link . "sftp://reaver/srv/plan.txt"))
                  ((title . "No type") (status . "open") (link . "the plan"))
                  ((title . "Bad heading") (status . "open") (heading . "NOT-A-HEADING"))
                  ((title . "Web") (status . "open") (link . "https://example.com/plan"))
                  ((title . "None") (status . "open"))))))
      (dolist (told '("#1 \"Missing heading\" link names no heading of ID NO-SUCH-ID"
                      "in the files of the agenda and of the ID locations"
                      "#2 \"Unknown session\" link agent-session:fake/conv-nobody names a session drover does not know"
                      "#3 \"Missing file\" link file:no-such-file.org names a file that does not exist"
                      "#4 \"Made up\" link sftp://reaver/srv/plan.txt has a type Org does not know, sftp"
                      "#5 \"No type\" link the plan names no link type"
                      "#6 \"Bad heading\" heading names no heading of ID NOT-A-HEADING"))
        (should (string-search told why)))
      (should-not (string-search "#7" why))
      (should-not (string-search "#8" why))
      (should-not (drover-items-list-of (drover-index-session '(fake . "me")))))
    ;; What can be what it says is kept.
    (let ((items (drover-items-test-items
                  (drover-items-test-set
                   `(((title . "Heading") (status . "open") (link . "[[id:H-TODO]]"))
                     ((title . "Session") (status . "open") (link . "[known](agent-session:fake/conv-other)"))
                     ((title . "File") (status . "open") (link . "file:notes.txt::*Top"))
                     ((title . "Absolute") (status . "open") (link . ,(expand-file-name "notes.txt" directory)))
                     ((title . "Web") (status . "open") (link . "https://example.com/plan"))
                     ((title . "Mail") (status . "open") (link . "[[mailto:val@example.com][Val]]"))
                     ((title . "None") (status . "open"))
                     ((title . "Its heading") (status . "open") (heading . "[[id:H-WAITING][vendor]]")))))))
      (should (equal (alist-get 'link (alist-get 2 items)) "[[agent-session:fake/conv-other][known]]"))
      (should (equal (alist-get 'link (alist-get 1 items)) "[[id:H-TODO]]"))
      (should-not (alist-get 'link (alist-get 7 items)))
      (should (equal (alist-get 'id (alist-get 'heading (alist-get 8 items))) "H-WAITING")))))

(ert-deftest drover-items-test-heading-statuses ()
  "An item with a heading takes the heading's status, whatever the agent said, and its sessions."
  (drover-items-test-with-tools
    (drover-task-note-session '(fake . "other") "H-STARTED")
    (let* ((cases '(("H-TODO" . "open") ("H-STARTED" . "open") ("H-WAITING" . "blocked")
                    ("H-SCHEDULED" . "scheduled") ("H-BLOCKED-SCHEDULED" . "scheduled")
                    ("H-DONE" . "done") ("H-CANCELED" . "decided") ("H-NONE" . "open")))
           (answer (drover-items-test-set (mapcar (lambda (case)
                                                    `((title . ,(car case)) (status . "blocked") (heading . ,(car case))))
                                                  cases)))
           (items (alist-get 'items answer)))
      (should (equal (mapcar (lambda (item) (cons (alist-get 'title item) (alist-get 'status item))) items)
                     cases))
      ;; A done or decided item goes nowhere.
      (should (equal (mapcar (lambda (item) (alist-get 'goes item)) items)
                     '("keep" "keep" "keep" "keep" "keep" "none" "none" "keep")))
      (should (equal (alist-get 'title (alist-get 'heading (nth 1 items))) "Port the parser"))
      ;; The sessions serving a heading.
      (should (equal (mapcar (lambda (session) (alist-get 'key session)) (alist-get 'sessions (nth 1 items)))
                     '("fake/other")))
      (should-not (alist-get 'archived (car (alist-get 'sessions (nth 1 items)))))
      (should-not (alist-get 'sessions (nth 0 items))))
    ;; The heading done in Org, the item is done.
    (with-current-buffer (find-buffer-visiting file)
      (goto-char (point-min))
      (search-forward "TODO Fix the cache key")
      (org-todo "DONE"))
    (should (equal (alist-get 'status (car (alist-get 'items (drover-anvil-test-json (drover-anvil--tool-items)))))
                   "done"))
    ;; The options decide.
    (let ((drover-task-decided-states '("DONE")))
      (should (eq (drover-task-org-status '(:todo "DONE" :done t)) 'decided))
      (should (eq (drover-task-org-status '(:todo "CANCELED" :done t)) 'done)))
    (let ((drover-task-blocked-states '("STARTED")))
      (should (eq (drover-task-org-status '(:todo "STARTED")) 'blocked))
      (should (eq (drover-task-org-status '(:todo "WAITING")) 'open)))))

(ert-deftest drover-items-test-other-hosts ()
  "The list of another host's session is that host's: one this host cannot ask is refused, the host named.
drover-remote-items-test.el reads and changes the lists of a host that answers."
  (drover-items-test-with-tools
    (let ((there (list (drover-anvil-test-peer-session "ses_1" :engine 'opencode :engine-id "ses_1"))))
      (drover-anvil-test-with-peer there
                                   (drover-backend-changed 'remote:core)
                                   (should (string-match-p "runs on core, which keeps its list: core is not a peer of this host"
                                                           (drover-items-test-refusal '(((title . "A") (status . "open")))
                                                                                      "remote:core/opencode/ses_1")))
                                   (should (string-match-p "runs on core, which keeps its list: core is not a peer"
                                                           (cadr (should-error (drover-anvil--tool-items "remote:core/opencode/ses_1")))))
                                   ;; Nothing of it is kept nor shown here.
                                   (should-not (drover-items-list-of
                                                (drover-index-session '(remote:core . (opencode . "ses_1")))))
                                   ;; A link to it is to a session drover knows.
                                   (should (drover-items-test-set '(((title . "There") (status . "open")
                                                                     (link . "agent-session://core/opencode/ses_1")))))))))

;;;; The list as a table

(ert-deftest drover-items-test-table ()
  "Both tools answer the list as the Markdown table drover shows the user.
A row an item: its number, its status after the side list's icon, its
title, the text of its link when it has one, then its sessions, each a
link followed by its status, and its next step while it is open or
blocked."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :directory #'ignore)
    (drover-items-test-with-tools
      (let ((drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
            (drover-items-destination-icons '((subagent . "@") (session . "+") (fork . "Y") (save . "~") (taken . ">"))))
        ;; A session without a list has no table.
        (should-not (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items))))
        (let* ((answer (drover-items-test-set
                        `(;; A title that is a link, whatever the link's own text.
                          ((title . "Cache key") (status . "open") (next . "Measure it")
                           (link . "[[https://example.com/cache][the bug]]"))
                          ;; No link, no session: a next step alone.
                          ((title . "Vendor | terms") (status . "blocked") (next . "Ask again"))
                          ((title . "Rotate the keys") (status . "scheduled") (next . "In December"))
                          ((title . "Old fix") (status . "done") (next . "Nothing"))
                          ;; Neither a link, a session nor a next step.
                          ((title . "Drop the cache") (status . "decided"))
                          ;; A session and no heading, alone, then with a next step: it took the item,
                          ;; which tells so after its status, as one the user sends away does, the icon
                          ;; a link to that session.
                          ((title . "Port the parser") (status . "open") (session . "fake/other"))
                          ((title . "Port [the] lexer") (status . "open") (session . "fake/other")
                           (next . "Review it"))
                          ;; A heading, which sets its status: given open, it waits there.  A bracket would end the link.
                          ((title . "Hear [back]") (status . "open") (heading . "H-WAITING")
                           (link . "[[id:H-WAITING]]")))
                        nil :json-false))
               (table (alist-get 'table answer)))
          (should (equal (split-string table "\n")
                         '("| # | Status | Item | Next |"
                           "|---|---|---|---|"
                           "| 1 | o open | [[https://example.com/cache][Cache key]] | Measure it |"
                           "| 2 | x blocked | Vendor \\| terms | Ask again |"
                           "| 3 | s scheduled | Rotate the keys |  |"
                           "| 4 | v done | Old fix |  |"
                           "| 5 | d decided | Drop the cache |  |"
                           "| 6 | o open [[agent-session:fake/conv-other][>]] | Port the parser | [[agent-session:fake/conv-other][Session other]] (idle) |"
                           "| 7 | o open [[agent-session:fake/conv-other][>]] | Port [the] lexer | [[agent-session:fake/conv-other][Session other]] (idle) · Review it |"
                           "| 8 | x blocked | [[id:H-WAITING][Hear (back)]] |  |")))
          ;; The same from the tool that reads, as drover holds the list then.
          (should (equal (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items))) table))
          (should (equal (drover-items-table (plist-get (drover-items-list-of (drover-index-session '(fake . "me")))
                                                        :items))
                         table))
          (should (equal (alist-get 'count answer) 8))
          (should (length= (alist-get 'items answer) 8))
          ;; A session that took an item, which no link names: its icon alone.
          (should (string-prefix-p "| 9 | o open > | Elsewhere |"
                                   (drover-items--table-row
                                    (list :id 9 :title "Elsewhere" :status 'open
                                          :session (list :key '(fake . "gone") :title "Gone"))))))
        ;; What drover holds after the call: a heading done since, a session working, one serving the heading too.
        (drover-items-test-todo file "H-WAITING" "DONE")
        (drover-task-note-session '(fake . "other") "H-WAITING")
        (drover-task-note-session '(fake . "me") "H-WAITING")
        (setq drover-test-sessions
              (list (drover-test-session "me" :engine 'fake :engine-id "conv-me" :directory directory
                                         :status 'working :updated 1.0)
                    (drover-test-session "other" :engine 'fake :engine-id "conv-other" :status 'working
                                         :updated 2.0)))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (let ((rows (split-string (alist-get 'table (drover-items-test-set
                                                     '(((id . 2) (title . "Vendor terms") (status . "open")))
                                                     nil :json-false))
                                  "\n")))
          (should (equal (nth 3 rows) "| 2 | o open | Vendor terms | Ask again |"))
          (should (equal (nth 7 rows)
                         "| 6 | o open [[agent-session:fake/conv-other][>]] | Port the parser | [[agent-session:fake/conv-other][Session other]] (working) |"))
          ;; Two sessions: both serve the heading, the latest first.
          (should (equal (nth 9 rows)
                         (concat "| 8 | v done | [[id:H-WAITING][Hear (back)]] | "
                                 "[[agent-session:fake/conv-other][Session other]] (working); "
                                 "[[agent-session:fake/conv-me][Session me]] (working) |"))))
        ;; A session of another host names its host; one no link names shows its title;
        ;; an archived one is told so; past three, how many more.
        (cl-letf (((symbol-function 'drover-items-sessions)
                   (lambda (item)
                     (and (eql (plist-get item :id) 1)
                          (list (drover-session-create :backend 'remote:core :id '(fake . "there") :host "core"
                                                       :engine 'fake :engine-id "conv-there"
                                                       :title "There" :status 'waiting)
                                (drover-test-session "b" :status 'working)
                                (drover-test-session "c" :engine 'fake :engine-id "conv-c"
                                                     :status 'idle :archived 1.0)
                                (drover-test-session "d" :status 'idle)
                                (drover-test-session "e" :status 'idle))))))
          (should (equal (nth 2 (split-string (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items)))
                                              "\n"))
                         (concat "| 1 | o open | [[https://example.com/cache][Cache key]] | "
                                 "[[agent-session://core/fake/conv-there][There]] (waiting); "
                                 "Session b (working); "
                                 "[[agent-session:fake/conv-c][Session c]] (archived); +2 more"
                                 " · Measure it |"))))
        ;; The status is plain text, its icon, a space, its word, then a space and the icon
        ;; of where it went for one a session took, a link to that session: no character that
        ;; shows otherwise than a space, as a figure space or a no-break space does in Emacs.
        (let ((table (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items)))))
          (should-not (string-match-p (format "[%c%c%c]" #x2007 #xa0 #x202f) table))
          (dolist (row (nthcdr 2 (split-string table "\n")))
            (should (string-match-p "\\`[a-z] [a-z]+\\(?: \\[\\[agent-session:[^]]+\\]\\[>\\]\\]\\)?\\'"
                                    (string-trim (nth 2 (split-string row "|")))))))
        ;; An icon that is none leaves the word alone.
        (let ((drover-items-status-icons nil))
          (should (string-search "| 4 | done | Old fix |"
                                 (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items))))))
        ;; Cut at its bound: whole rows, the last telling how many items were left out.
        (let* ((whole (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items))))
               (drover-items-table-limit 260)
               (cut (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items))))
               (rows (split-string cut "\n")))
          (should (length> whole 260))
          (should-not (length> cut 260))
          ;; Three rows fit, with the row telling of the five others.
          (should (equal (butlast rows) (seq-take (split-string whole "\n") 5)))
          (should (equal (car (last rows)) "| … | | 5 more items, left out of this table | |"))
          ;; The items themselves are all told.
          (should (length= (alist-get 'items (drover-anvil-test-json (drover-anvil--tool-items))) 8))
          ;; One left out is one item.
          (let ((drover-items-table-limit (- (length whole) 10)))
            (should (string-suffix-p "| … | | 1 more item, left out of this table | |"
                                     (alist-get 'table (drover-anvil-test-json (drover-anvil--tool-items)))))))))))

;;;; The sessions serving a heading

(ert-deftest drover-items-test-archived-sessions ()
  "An item tells the sessions that served its heading and were archived since.
A session that takes an item is wrapped up once it is done, and
archived: by drover, or by its backend, which tells of it once the
archived sessions are fetched."
  (drover-items-test-with-tools
    (let ((there nil))
      (drover-handoff-test-add
       :archived (lambda (callback)
                   (funcall callback
                            (list (drover-test-session "wrapped" :engine 'fake :engine-id "conv-wrapped"
                                                       :archived (- drover-test-now 60) :status 'idle))))
       :archive (lambda (session) (push (drover-session-id session) there)))
      (setq drover-test-sessions
            (append drover-test-sessions
                    (list (drover-test-session "closing" :engine 'fake :engine-id "conv-closing" :status 'idle))))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      ;; One its backend archived, whose first prompt links the heading; one drover archives.
      (drover-task-note-session '(fake . "wrapped") "H-DONE")
      (drover-task-note-session '(fake . "closing") "H-DONE")
      (drover-task-note-session '(fake . "other") "H-DONE")
      (drover-items-test-set '(((title . "Shipped") (status . "open") (heading . "H-DONE"))) nil :json-false)
      (let ((drover-archive-function nil))
        (drover-archive-session (drover-index-session '(fake . "closing"))))
      (setq drover-test-sessions (seq-remove (lambda (session) (equal (drover-session-id session) "closing"))
                                             drover-test-sessions))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (should-not (seq-find (lambda (session) (equal (drover-session-id session) "wrapped")) (drover-sessions)))
      ;; Read: the archived sessions are fetched for its headings, and told as archived.
      (let* ((answer (drover-anvil-test-json (drover-anvil--tool-items)))
             (sessions (alist-get 'sessions (car (alist-get 'items answer)))))
        (should (memq 'archived drover--fetch-kept))
        (should (equal (mapcar (lambda (session) (alist-get 'key session)) sessions)
                       '("fake/other" "fake/wrapped")))
        (should-not (alist-get 'archived (nth 0 sessions)))
        (should (eq (alist-get 'archived (nth 1 sessions)) t))
        (should (equal (alist-get 'title (nth 1 sessions)) "Session wrapped")))
      ;; The live ones alone serve what waits for them.
      (let ((info (drover-items-heading-info (car (plist-get (drover-items-list-of (drover-index-session '(fake . "me")))
                                                            :items)))))
        (should (equal (mapcar #'drover-session-id (drover-task-sessions info)) '("other")))
        (should (equal (mapcar #'drover-session-id (drover-task-sessions info t)) '("other" "wrapped")))))))

(ert-deftest drover-items-test-serving-table-kept ()
  "The sessions serving headings are found once, and anew once what they come from changed.
That is a session reported changed, a task noted, or the buffer
selected that chooses which backend's record of a conversation two
backends show is kept."
  (let ((drover-items--serving-cache nil)
        (drover-task--noted (make-hash-table :test #'equal))
        (drover-task--ids (make-hash-table :test #'eq))
        (other (generate-new-buffer " other"))
        (own (generate-new-buffer " fake"))
        (conversation (cons :conversation '(opencode . "ses_1"))))
    (unwind-protect
        (drover-test-with-backend (list (drover-test-session "a" :engine 'opencode :engine-id "ses_1")
                                        (drover-test-session "b"))
          (drover-test-register-simple
           'other (list (drover-session-create :backend 'other :id "x" :engine 'opencode :engine-id "ses_1"))
           :buffer (lambda (_) other))
          (setf (alist-get 'fake drover--backends)
                (append (list :buffer (lambda (session) (and (equal (drover-session-id session) "a") own)))
                        (alist-get 'fake drover--backends)))
          (drover-task-note-session '(fake . "b") "H-1")
          (switch-to-buffer own)
          (let ((first (drover-items--serving-table)))
            (should (eq (drover-items--serving-table) first))
            (should (equal (mapcar #'drover-session-key (gethash conversation first)) '((fake . "a"))))
            (should (equal (mapcar #'drover-session-key (gethash "H-1" first)) '((fake . "b"))))
            ;; The other backend's buffer selected: its record is the conversation's now.
            (switch-to-buffer other)
            (let ((second (drover-items--serving-table)))
              (should-not (eq second first))
              (should (equal (mapcar #'drover-session-key (gethash conversation second)) '((other . "x"))))
              (should (eq (drover-items--serving-table) second))
              ;; A task noted.
              (drover-task-note-session '(fake . "b") "H-2")
              (let ((third (drover-items--serving-table)))
                (should-not (eq third second))
                (should (equal (mapcar #'drover-session-key (gethash "H-2" third)) '((fake . "b"))))
                (should-not (gethash "H-1" third))
                ;; A change reported, before its hook runs.
                (drover-backend-changed 'fake)
                (should-not (eq (drover-items--serving-table) third))))))
      (kill-buffer other)
      (kill-buffer own))))

;;;; No review, and when the list shows

(ert-deftest drover-items-test-no-review ()
  "No list waits for a review: the argument review is accepted and ignored, and nothing tells one."
  (drover-items-test-with-tools
    (dolist (review '(nil t :json-false "false"))
      (let ((answer (drover-items-test-set '(((title . "Quiet") (status . "open"))) nil review)))
        (should (equal (alist-get 'outcome answer) "kept"))
        (should-not (assq 'review answer))
        (should-not (assq 'asked_since answer))
        (should-not (alist-get 'note answer))))
    (let ((list (drover-items-list-of (drover-index-session '(fake . "me")))))
      (should (length= (plist-get list :items) 4))
      (should-not (plist-member list :asked)))
    (should-not (assq 'review (drover-anvil-test-json (drover-anvil--tool-items))))
    ;; The tool says so, on one line.
    (should (string-search "The argument review is accepted and ignored."
                           (plist-get (cdr (seq-find (lambda (tool) (equal (plist-get (cdr tool) :id)
                                                                           "drover-session-items-set"))
                                                     drover-anvil--tools))
                                      :description)))
    ;; Its session is as its backend tells it.
    (drover-anvil-test-set-status "me" 'idle)
    (drover-changed-now)
    (should-not (drover-session-attention-p (drover-index-session '(fake . "me"))))))

(ert-deftest drover-items-test-shown-when-given-whole ()
  "The answer tells whether drover shows the list: given as a whole, not after an update of a longer list."
  (should (drover-items-given-whole-p '(:items ((:id 1) (:id 2))) '(nil)))
  (should (drover-items-given-whole-p '(:items ((:id 1) (:id 2))) '(2 1)))
  (should (drover-items-given-whole-p '(:items ((:id 1) (:id 2))) '(1 nil)))
  (should-not (drover-items-given-whole-p '(:items ((:id 1) (:id 2))) '(2)))
  (should-not (drover-items-given-whole-p '(:items ((:id 1) (:id 2))) nil))
  (drover-items-test-with-tools
    ;; A call that adds items gives the list as a whole: as /threads does.
    (let ((answer (drover-items-test-set '(((title . "One") (status . "open")) ((title . "Two") (status . "open"))))))
      (should (eq (alist-get 'show answer) t))
      (should (stringp (alist-get 'table answer))))
    ;; One that updates an item of a longer list shows nothing, its table told all the same.
    (let ((answer (drover-items-test-set '(((id . 1) (title . "One") (status . "done"))))))
      (should (eq (alist-get 'show answer) :false))
      (should (stringp (alist-get 'table answer))))
    ;; One that gives every item, and one that adds an item with its update, show it.
    (should (eq (alist-get 'show (drover-items-test-set '(((id . 2) (title . "Two") (status . "done"))
                                                          ((id . 1) (title . "One") (status . "done")))))
                t))
    (should (eq (alist-get 'show (drover-items-test-set '(((id . 2) (title . "Two") (status . "open"))
                                                          ((title . "Three") (status . "open")))))
                t))
    ;; Another session's list, named by its key, is not the caller's view's to show.
    (should (eq (alist-get 'show (drover-items-test-set '(((title . "Theirs") (status . "open"))) "fake/other"))
                :false))
    ;; The caller naming itself gives its own.
    (should (eq (alist-get 'show (drover-items-test-set '(((title . "Four") (status . "open"))) "fake/me")) t))
    ;; Reading the list tells its table, and nothing of showing.
    (let ((answer (drover-anvil-test-json (drover-anvil--tool-items))))
      (should (stringp (alist-get 'table answer)))
      (should-not (assq 'show answer)))))

(ert-deftest drover-items-test-shown-in-a-listing-turn ()
  "In a turn of /threads, a call shows the list whatever items it gave.
An agent sent /threads gave the 16 items of a list of 22 that changed:
that gave no list as a whole, and the user saw no list."
  (should (drover-items-list-command-p "/threads"))
  (should (drover-items-list-command-p " /threads 3\nand more"))
  (should-not (drover-items-list-command-p "/turns"))
  (should-not (drover-items-list-command-p "/threadsmore"))
  (should-not (drover-items-list-command-p nil))
  (drover-items-test-with-tools
    (drover-items-test-set '(((title . "One") (status . "open")) ((title . "Two") (status . "open"))))
    (cl-flet ((update ()
                (drover-items-test-set '(((id . 1) (title . "One") (status . "done")))))
              (taken (job)
                (let ((deadline (+ (float-time) 5))
                      (answer nil))
                  (while (and (eq (alist-get 'pending (setq answer (drover-anvil-test-json (drover-anvil--tool-job job))))
                                  t)
                              (< (float-time) deadline))
                    (accept-process-output nil 0.02))
                  answer)))
      ;; A turn /threads began, as a command or typed.
      (let ((drover-test-recaps '(("me" :command "/threads" :prompt "List every item"))))
        (should (eq (alist-get 'show (update)) t)))
      (let ((drover-test-recaps '(("me" :prompt "/threads"))))
        (should (eq (alist-get 'show (update)) t)))
      ;; Any other turn, or none told: an update shows nothing.
      (let ((drover-test-recaps '(("me" :command "/turns" :prompt "/threads listed them"))))
        (should (eq (alist-get 'show (update)) :false)))
      (let ((drover-test-recaps '(("me" :failure "No transcript"))))
        (should (eq (alist-get 'show (update)) :false)))
      ;; Another session's list is not the caller's view's to show, whatever its turn.
      (let ((drover-test-recaps '(("me" :command "/threads") ("other" :command "/threads"))))
        (drover-items-test-set '(((title . "Theirs") (status . "open")) ((title . "More") (status . "open")))
                               "fake/other")
        (should (eq (alist-get 'show (drover-items-test-set '(((id . 1) (title . "Theirs") (status . "done")))
                                                            "fake/other"))
                    :false)))
      ;; A backend telling the turn later: the answer waits for it.
      (let* ((drover-test-recap-later t)
             (drover-test-recap-pending nil)
             (pending (update)))
        (should (eq (alist-get 'pending pending) t))
        (funcall (cdr (pop drover-test-recap-pending)) '(:command "/threads"))
        (should (eq (alist-get 'show (taken (alist-get 'job pending))) t)))
      ;; One that never tells: the call shows by what it gave, within its wait.
      (let* ((drover-test-recap-later t)
             (drover-test-recap-pending nil)
             (drover-anvil--items-turn-wait 0.05)
             (pending (update)))
        (should (eq (alist-get 'pending pending) t))
        (let ((answer (taken (alist-get 'job pending))))
          (should (equal (alist-get 'outcome answer) "kept"))
          (should (eq (alist-get 'show answer) :false)))))))

;;;; The side list and applying

(defmacro drover-items-test-with-view (&rest body)
  "Run BODY over the hand-off fixture's session s1, holding a list, the Org fixture visited.
The list's items: 1, with a link and a next step; 2, done; 3, with a
heading, WAITING; 4; 5, with a note.  Places are read by
`org-refile-get-location', which answers the heading Projects/Notes of
the Org fixture, the place offered recorded in `asked'.  The frame is
160 columns wide, so that both side lists show; the icons are plain
characters, one column wide in every Emacs."
  (declare (indent 0) (debug t))
  `(let ((read-place (symbol-function 'drover-handoff-read-place))
         (size (cons (frame-width) (frame-height)))
         (asked nil)
         (drover-list-side-window-side 'left)
         (drover-list-side-window-width 36)
         (drover-list-side-window-slot 0)
         (drover-list-age-interval nil)
         (opencode-session-status-icons '((waiting . "!") (failed . "✗") (done . "✓")
                                          (retrying . "↻") (working . "◐") (idle . "·")))
         (opencode-session-status-animation-interval nil)
         (opencode-archived-icon "▣")
         (drover-items-destination-icons '((keep . "=") (subagent . "@") (session . "+") (fork . "Y") (save . "~")
                                           (taken . ">")))
         (drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d"))))
     (drover-items-test-with-org
       (drover-handoff-test-with
        ;; The first agenda file holds the targets of the current buffer.
        (setq org-agenda-files (list file))
        (cl-letf (((symbol-function 'drover-handoff-read-place) read-place)
                  ((symbol-function 'org-refile-get-location)
                   (lambda (prompt &optional default-buffer _new-nodes)
                     (push (list prompt (car org-refile-history) default-buffer) asked)
                     (let ((marker (with-current-buffer (find-buffer-visiting file)
                                     (goto-char (point-min))
                                     (re-search-forward "^\\*\\* Notes")
                                     (copy-marker (line-beginning-position)))))
                       (list "work.org/Projects/Notes/" file nil marker)))))
          (drover-items-set (drover-find 'fake "s1")
                            (list (list :title "Cache key" :status 'open
                                        :link '("https://example.com/cache" . "the bug") :next "Measure it")
                                  (list :title "Old fix" :status 'done)
                                  (list :title "Vendor" :status 'open :heading "H-WAITING")
                                  (list :title "Rename" :status 'open)
                                  (list :title "Benchmark" :status 'open :note "Later\non")))
          (unwind-protect
              (progn
                (set-frame-size (selected-frame) 160 50)
                (switch-to-buffer drover-handoff-test-buffer)
                ,@body)
            (dolist (buffer (buffer-list))
              (when (or (eq (buffer-local-value 'major-mode buffer) 'drover-items-mode)
                        (with-current-buffer buffer (derived-mode-p 'drover-list-mode)))
                (kill-buffer buffer)))
            (let ((ignore-window-parameters t))
              (delete-other-windows (seq-find (lambda (window) (not (window-parameter window 'window-side)))
                                              (window-list nil 'nomini))))
            (switch-to-buffer "*scratch*")
            (drover-list--stop-timer 'drover-list--place-timer)
            (set-frame-parameter nil 'drover-list-sidebar-aside nil)
            (set-frame-parameter nil 'drover-list-sidebar-kept nil)
            (set-frame-size (selected-frame) (car size) (cdr size))))))))

(defun drover-items--handed-over-result (session target)
  "Return what handing a piece of SESSION over to TARGET keeps, with no item matched."
  (let ((result nil))
    (cl-letf (((symbol-function 'drover-cheap-generate)
               (lambda (_prompt _system callback &rest _) (funcall callback (list :text "0")) #'ignore)))
      (drover-items-hand-over session "One more piece." (drover-items-session-of target)
                              (lambda (kept) (setq result kept))))
    result))

(defun drover-items-test-view ()
  "Show the side list of items, select it, and return its buffer."
  (unless (drover-items--side-window)
    (drover-items))
  (select-window (drover-items--side-window))
  (window-buffer))

(defun drover-items-test-lines ()
  "Return the lines of the side list that show, without their properties."
  (with-current-buffer (drover-items--buffer)
    (let ((lines nil))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          ;; Hidden by its section, not by the invisible character its line begins with.
          (unless (seq-some (lambda (overlay) (overlay-get overlay 'invisible)) (overlays-at (point)))
            (push (buffer-substring-no-properties (if (get-text-property (point) 'invisible) (1+ (point)) (point))
                                                  (line-end-position))
                  lines))
          (forward-line 1)))
      (nreverse lines))))

(defun drover-items-test-goes ()
  "Return where each item of the side list's list goes, by number."
  (drover-items-test-goes-of "s1"))

(defun drover-items-test-goes-of (id)
  "Return where each item of the list of the fake session ID goes, by number."
  (mapcar (lambda (item) (cons (plist-get item :id) (drover-items-goes item)))
          (plist-get (drover-items-list-of (drover-find 'fake id)) :items)))

(defun drover-items-test-choose (number goes)
  "Say the item NUMBER of the list of s1 goes to GOES, as the user's choice."
  (with-current-buffer (drover-items--buffer t)
    (let ((drover-items--view-key (drover-items--key (drover-find 'fake "s1"))))
      (drover-items--set-goes (drover-items--find (drover-items--list drover-items--view-key) number) goes))))

(ert-deftest drover-items-test-drawn-anew-leaves-no-markers ()
  "Drawing the side list again and again keeps no marker of the drawings before."
  (drover-items-test-with-view
    (with-current-buffer (drover-items-test-view)
      (drover-test-forgets-sections #'drover-items--draw)
      ;; Nor does showing the list of a session.
      (drover-test-forgets-sections (lambda () (drover-items--show-session (drover-find 'fake "s1")))))))

(ert-deftest drover-items-test-side-toggle ()
  "The side list shows and hides with one command, on the side opposite to the sidebar's."
  (drover-items-test-with-view
    (let ((origin (selected-window)))
      (should-not (drover-items--side-window))
      (drover-items)
      (let ((window (drover-items--side-window)))
        (should (window-live-p window))
        ;; Shown, not selected, as the sidebar is.
        (should (eq (selected-window) origin))
        (should (equal (buffer-name (window-buffer window)) "*drover items*"))
        (should (eq (window-parameter window 'window-side) 'right))
        ;; The sidebar's width, slot and settings.
        (should (= (window-total-width window) 36))
        (should (eql (window-parameter window 'window-slot) 0))
        (should (window-parameter window 'no-delete-other-windows))
        (should (window-parameter window 'no-other-window))
        (should (eq (window-dedicated-p window) t))
        (should (window-preserved-size window t))
        (should (equal (seq-take (window-fringes window) 2) '(0 0)))
        (with-current-buffer (window-buffer window)
          (should (eq major-mode 'drover-items-mode))
          ;; The sidebar's look: its face, no cursor, no header line of columns.
          (should drover-list-sidebar-look)
          (should (memq 'drover-list (alist-get 'default face-remapping-alist)))
          (should-not cursor-type)
          (should-not header-line-format)))
      ;; Beside the sidebar, each on its side.
      (drover-list-side)
      (should (eq (window-parameter (drover-list--side-window) 'window-side) 'left))
      (should (window-live-p (drover-items--side-window)))
      (should (eq (selected-window) origin))
      ;; Again, it hides; its buffer stays.
      (drover-items)
      (should-not (drover-items--side-window))
      (should (get-buffer "*drover items*"))
      (should (window-live-p (drover-list--side-window)))
      (should (eq (selected-window) origin))
      ;; With a prefix argument, the same key moves there and back.
      (drover-items '(4))
      (should (eq (selected-window) (drover-items--side-window)))
      (drover-items '(4))
      (should (eq (selected-window) origin))
      (drover-items '(4))
      ;; q hides it, as * does there.
      (should (eq (key-binding (kbd "*")) #'drover-items))
      (call-interactively (key-binding (kbd "q")))
      (should-not (drover-items--side-window))
      (should (eq (selected-window) origin))
      ;; The sidebar on the right, it shows on the left.
      (let ((drover-list-side-window-side 'right))
        (drover-items)
        (should (eq (window-parameter (drover-items--side-window) 'window-side) 'left))))))

(ert-deftest drover-items-test-follows-the-session ()
  "The side list shows the list of the session the user is on, and follows as that changes."
  (drover-items-test-with-view
    (let ((origin (selected-window)))
      (setq drover-test-sessions
            (append drover-test-sessions
                    (list (drover-test-session "s2" :engine 'handfake :engine-id "conv-2" :status 'working)
                          (drover-test-session "s3" :engine 'handfake :engine-id "conv-3" :status 'idle))))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (drover-items-set (drover-find 'fake "s2") (list (list :title "Only one" :status 'blocked)))
      ;; The session of the selected window's buffer.
      (drover-items)
      (should (equal (drover-items-test-shown) "· Session s1"))
      (should (equal (length (drover-items-test-lines)) 5))
      ;; Nothing changed: it stays.
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s1"))
      ;; In a list of sessions, the session at point.
      (drover-list-side '(4))
      (with-current-buffer (window-buffer (selected-window))
        (goto-char (oref (drover-list--find-session '(fake . "s2")) start))
        (drover-items--follow)
        (should (equal (drover-items-test-lines) '("x   1 Only one")))
        ;; A session without a list has one line saying so.
        (goto-char (oref (drover-list--find-session '(fake . "s3")) start))
        (drover-items--follow)
        (should (equal (drover-items-test-lines) '("No items")))
        ;; A row, where point is: every line of the side list can be reached.
        (with-current-buffer (drover-items--buffer)
          (should (= (point) (point-min)))
          (should (drover-list--row-start-p (point-min)))
          (should (eq (oref (drover-items--row-at-point) value) 'none))))
      ;; From a buffer telling no session, it keeps what it shows, whatever
      ;; the session at point in the list shown.
      (select-window origin)
      (switch-to-buffer (get-buffer-create "*other notes*"))
      (with-current-buffer (window-buffer (drover-list--side-window))
        (set-window-point (drover-list--side-window) (oref (drover-list--find-session '(fake . "s2")) start)))
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s3"))
      (drover-list-side)
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s3"))
      ;; Back in a session's buffer, that session's.
      (switch-to-buffer drover-handoff-test-buffer)
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s1"))
      ;; In the side list itself, the session it shows.
      (select-window (drover-items--side-window))
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s1"))
      (should (equal (drover-session-id (drover-session-at-point)) "s1"))
      ;; Commands and windows changing have it follow, once Emacs is idle.
      (select-window origin)
      (with-current-buffer drover-handoff-test-buffer
        (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s2"))))
      (should (memq #'drover-items--follow-soon (default-value 'post-command-hook)))
      (drover-items--follow-soon)
      (should (timerp drover-items--follow-timer))
      (drover-items--follow-now)
      (should (equal (drover-items-test-shown) "◐ Session s2"))
      ;; Its list changing draws it again.
      (drover-items-set (drover-find 'fake "s2") (list (list :title "Another" :status 'open)))
      (should (equal (drover-items-test-lines) '("x   1 Only one" "o   2 Another")))
      ;; And so does its session changing.
      (setq drover-test-sessions
            (mapcar (lambda (session)
                      (if (equal (drover-session-id session) "s2")
                          (drover-test-session "s2" :engine 'handfake :engine-id "conv-2" :status 'done)
                        session))
                    drover-test-sessions))
      (drover-backend-changed 'fake "s2")
      (drover-changed-now)
      (should (equal (drover-items-test-shown) "✓ Session s2"))
      ;; Killed, it follows nothing more.
      (kill-buffer (drover-items--buffer))
      (should-not (memq #'drover-items--follow-soon (default-value 'post-command-hook)))
      (should-not (memq #'drover-items--on-change drover-changed-hook)))))

;;;; The session the side list follows

(defmacro drover-items-test-with-sessions (&rest body)
  "Run BODY over the view fixture with sessions s2, working, and s3, idle, more.
`other' is the buffer of s2, which tells it; `notes' a buffer telling no
session.  Each of s1, s2 and s3 has a list, of one item named after it
for s2 and s3.  The prompt, if BODY shows it, is killed after."
  (declare (indent 0) (debug t))
  `(drover-items-test-with-view
     (let ((other (generate-new-buffer " *s2 session*"))
           (notes (generate-new-buffer "*other notes*")))
       (setq drover-test-sessions
             (append drover-test-sessions
                     (list (drover-test-session "s2" :engine 'handfake :engine-id "conv-2" :status 'working)
                           (drover-test-session "s3" :engine 'handfake :engine-id "conv-3" :status 'idle))))
       (drover-backend-changed 'fake)
       (drover-changed-now)
       (drover-items-set (drover-find 'fake "s2") (list (list :title "Of s2" :status 'open)))
       (drover-items-set (drover-find 'fake "s3") (list (list :title "Of s3" :status 'open)))
       (with-current-buffer other
         (setq-local drover-session-at-point-function (lambda () (drover-find 'fake "s2"))))
       (unwind-protect
           (progn ,@body)
         (when-let* ((prompt (get-buffer drover-prompt-buffer-name)))
           (kill-buffer prompt))
         (kill-buffer other)
         (kill-buffer notes)))))

(defun drover-items-test-shown ()
  "Return the session whose list the side list shows, as lists draw it, or nil.
The glyph of its status, then its title: the side list names it nowhere."
  (with-current-buffer (drover-items--buffer)
    (when-let* ((record (drover-items--view-record)))
      (format "%s %s"
              (substring-no-properties (opencode-session-status-glyph (drover-session-status record)))
              (drover-session-display-title record)))))

(defun drover-items-test-followed ()
  "Have the side list follow the user, and return the session it shows.
As `drover-items-test-shown' tells it."
  (drover-items--follow)
  (drover-items-test-shown))

(defun drover-items-test-sidebar-at (id)
  "Show the sidebar, without selecting it, its point on the fake session ID."
  (unless (drover-list--side-window)
    (drover-list-side))
  (with-current-buffer (window-buffer (drover-list--side-window))
    (set-window-point (drover-list--side-window) (oref (drover-list--find-session (cons 'fake id)) start))))

(ert-deftest drover-items-test-follows-a-session-buffer ()
  "The selected window showing a session's buffer, the side list follows that session.
Whatever the session at point in the sidebar; a buffer a front end
shows a session in, without being its own, is that session's too."
  (drover-items-test-with-sessions
    (drover-items)
    (should (equal (drover-items-test-followed) "· Session s1"))
    (drover-items-test-sidebar-at "s3")
    ;; Its own buffer.
    (switch-to-buffer other)
    (should (equal (drover-items-test-followed) "◐ Session s2"))
    (should (equal (drover-items-test-lines) '("o   1 Of s2")))
    (switch-to-buffer drover-handoff-test-buffer)
    (should (equal (drover-items-test-followed) "· Session s1"))
    ;; A buffer telling no session of its own, in which a front end shows one,
    ;; as agent-shell shows a shell in its viewport.
    (let ((drover-shown-session-functions
           (list (lambda (buffer) (and (eq buffer notes) (drover-find 'fake "s2"))))))
      (switch-to-buffer notes)
      (should (eq (drover-shown-session notes) (drover-find 'fake "s2")))
      (should (equal (drover-items-test-followed) "◐ Session s2")))
    ;; In another window of the frame, selected.
    (switch-to-buffer drover-handoff-test-buffer)
    (select-window (split-window-right))
    (switch-to-buffer other)
    (should (equal (drover-items-test-followed) "◐ Session s2"))
    (other-window -1)
    (should (eq (window-buffer) drover-handoff-test-buffer))
    (should (equal (drover-items-test-followed) "· Session s1"))))

(ert-deftest drover-items-test-follows-beside-the-prompt ()
  "The selected window showing drover's prompt, the side list follows the session beside it.
The session the frame's main window shows; when it shows none, the
session the prompt was set to go to; else it keeps what it shows.  Never
the session at point in the sidebar."
  (drover-items-test-with-sessions
    (drover-items)
    (drover-items-test-sidebar-at "s3")
    (should (equal (drover-items-test-followed) "· Session s1"))
    ;; The prompt, in its side window, beside the buffer of s2.
    (switch-to-buffer other)
    (let ((main (selected-window)))
      (drover-prompt--display (drover-prompt-buffer t))
      (should (eq (window-buffer) (drover-prompt-buffer)))
      (should (window-parameter nil 'window-side))
      (should (eq (drover-items--beside (selected-window)) main))
      (should (equal (drover-items-test-followed) "◐ Session s2"))
      ;; The main window shows another session: that one.
      (with-selected-window main
        (switch-to-buffer drover-handoff-test-buffer))
      (should (equal (drover-items-test-followed) "· Session s1"))
      ;; It shows no session, and the prompt goes nowhere chosen: kept.
      (with-selected-window main
        (switch-to-buffer notes))
      (should (equal (drover-items-test-followed) "· Session s1"))
      ;; No session shown, the session the prompt was set to go to.
      (with-current-buffer (drover-prompt-buffer)
        (setq drover-prompt--chosen-session
              (list :key '(fake . "s3") :title "Session s3" :session (drover-find 'fake "s3"))))
      (should (equal (drover-items-test-followed) "· Session s3"))
      (should (equal (drover-items-test-lines) '("o   1 Of s3")))
      ;; A session shown again comes before the one chosen.
      (with-selected-window main
        (switch-to-buffer other))
      (should (equal (drover-items-test-followed) "◐ Session s2")))
    ;; A prompt shown in an ordinary window sits beside the window used before it.
    (let ((drover-prompt-display-action '((display-buffer-pop-up-window))))
      (kill-buffer (drover-prompt-buffer))
      (switch-to-buffer drover-handoff-test-buffer)
      (let ((main (selected-window)))
        (drover-prompt--display (drover-prompt-buffer t))
        (should (eq (window-buffer) (drover-prompt-buffer)))
        (should-not (window-parameter nil 'window-side))
        (should (eq (drover-items--beside (selected-window)) main))
        (should (equal (drover-items-test-followed) "· Session s1"))))))

(ert-deftest drover-items-test-follows-the-list ()
  "The selected window showing drover's sidebar or list, the side list follows the session at point."
  (drover-items-test-with-sessions
    (drover-items)
    (should (equal (drover-items-test-followed) "· Session s1"))
    ;; The sidebar.
    (drover-list-side '(4))
    (should (eq (selected-window) (drover-list--side-window)))
    (goto-char (oref (drover-list--find-session '(fake . "s2")) start))
    (should (equal (drover-items-test-followed) "◐ Session s2"))
    (goto-char (oref (drover-list--find-session '(fake . "s3")) start))
    (should (equal (drover-items-test-followed) "· Session s3"))
    ;; The list, in an ordinary window.
    (select-window (drover-list--main-window))
    (let ((drover-list-display-action '((display-buffer-same-window))))
      (drover-list))
    (should (buffer-local-value 'drover-view-p (window-buffer)))
    (should-not (window-parameter nil 'window-side))
    (goto-char (oref (drover-list--find-session '(fake . "s2")) start))
    (should (equal (drover-items-test-followed) "◐ Session s2"))))

(ert-deftest drover-items-test-keeps-elsewhere ()
  "The selected window showing no session, the side list keeps what it shows.
Whatever the session at point in the sidebar, or the session another
window shows; and so while it is itself selected, or a minibuffer is."
  (drover-items-test-with-sessions
    (drover-items)
    (should (equal (drover-items-test-followed) "· Session s1"))
    (drover-items-test-sidebar-at "s2")
    (switch-to-buffer notes)
    (should-not (drover-items--session-on))
    (should (equal (drover-items-test-followed) "· Session s1"))
    ;; Another window showing a session, not selected.
    (let ((beside (split-window-right)))
      (set-window-buffer beside other)
      (should (equal (drover-items-test-followed) "· Session s1"))
      (delete-window beside))
    ;; The side list itself.
    (select-window (drover-items--side-window))
    (should (equal (drover-items-test-followed) "· Session s1"))
    ;; Shown anew from such a buffer, it shows the session the menu acts on:
    ;; the one at point in the sidebar.
    (select-window (drover-list--main-window))
    (drover-items)
    (should-not (drover-items--side-window))
    (drover-items)
    (should (equal (drover-items-test-shown) "◐ Session s2"))))

;;;; A list that changes while it shows

;; Whatever changes what the side list shows of a list draws it again,
;; no key pressed: the list kept (a tool, where an item goes),
;; the state of a heading in Org, the sessions serving a heading; and
;; the side list goes on following the user.  The same tests run across
;; hosts in drover-remote-items-test.el.

(defun drover-items-test-until (predicate &optional seconds)
  "Wait until PREDICATE returns non-nil, SECONDS at most, 5 by default.
Timers run meanwhile, no key is pressed.  Return what PREDICATE returned
last."
  (let ((deadline (+ (float-time) (or seconds 5)))
        value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    value))

(defun drover-items-test-shows (lines &optional seconds)
  "Wait until the side list shows LINES, SECONDS at most, 5 by default.
Timers run meanwhile, no key is pressed.  Return non-nil when it does."
  (drover-items-test-until (lambda () (equal (drover-items-test-lines) lines)) seconds))

(defmacro drover-items-test-kept-fresh (&rest body)
  "Run BODY over the fixture of sessions, lists looked at every twentieth of a second."
  (declare (indent 0) (debug t))
  `(let ((drover-items-fresh-interval 0.05))
     (when (timerp drover-items--fresh-timer)
       (cancel-timer drover-items--fresh-timer))
     (setq drover-items--fresh-timer nil)
     (unwind-protect
         (drover-items-test-with-sessions ,@body)
       (when (timerp drover-items--fresh-timer)
         (cancel-timer drover-items--fresh-timer))
       (setq drover-items--fresh-timer nil))))

(defun drover-items-test-todo (file id state)
  "Give the heading of ID in the Org FILE the state STATE, in its buffer, unsaved."
  (with-current-buffer (find-buffer-visiting file)
    (org-with-wide-buffer
     (goto-char (point-min))
     (re-search-forward (format "^:ID: %s$" id))
     (org-back-to-heading t)
     (let ((org-log-done nil) (org-todo-log-states nil))
       (org-todo state)))))

(ert-deftest drover-items-test-shows-the-list-changing ()
  "The list of a session changing shows in the side list: a tool, where an item goes.
And what changed while the side list showed another session, as the
user comes back."
  (drover-items-test-kept-fresh
    (let* ((s1 (drover-find 'fake "s1"))
           (key (drover-items--key s1)))
      (drover-items)
      (should (equal (drover-items-test-lines)
                     '("o   1 Cache key" "v   2 Old fix" "x   3 Vendor" "o   4 Rename" "o   5 Benchmark")))
      ;; Its agent gives an item with the tool.
      (drover-items-set s1 (list (list :title "Later" :status 'open)))
      (should (equal (last (drover-items-test-lines)) '("o   6 Later")))
      ;; Where an item goes is said elsewhere, as another host asks.
      (drover-items-set-goes key 1 'session)
      (should (equal (nth 0 (drover-items-test-lines)) "o + 1 Cache key"))
      ;; The session told: its line stays, its choice now told.
      (drover-items-tell s1 key)
      (should (equal (nth 0 (drover-items-test-lines)) "o + 1 Cache key"))
      (drover-items-set s1 (list (list :id 4 :title "Rename" :status 'blocked)))
      (should (equal (nth 3 (drover-items-test-lines)) "x   4 Rename"))
      ;; On another session, as commands and windows changing have it follow.
      (should (memq #'drover-items--follow-soon (default-value 'post-command-hook)))
      (switch-to-buffer other)
      (drover-items--follow-now)
      (should (equal (drover-items-test-lines) '("o   1 Of s2")))
      ;; Meanwhile the list of the first changes: an item, a heading done.
      (drover-items-set s1 (list (list :title "Meanwhile" :status 'open)))
      (drover-items-test-todo file "H-WAITING" "DONE")
      (should (equal (drover-items-test-lines) '("o   1 Of s2")))
      ;; Back: as it is now.
      (switch-to-buffer drover-handoff-test-buffer)
      (drover-items--follow-now)
      (should (equal (drover-items-test-lines)
                     '("o + 1 Cache key" "v   2 Old fix" "v   3 Vendor" "x   4 Rename" "o   5 Benchmark"
                       "o   6 Later" "o   7 Meanwhile"))))))

(ert-deftest drover-items-test-shows-a-heading-changing-state ()
  "The heading of an item changing state in Org shows in the side list, no key pressed.
Nothing tells drover of it: the list shown is looked at every few
seconds, its headings read again only when their buffer changed."
  (drover-items-test-kept-fresh
    (let ((reads 0)
          (read (symbol-function 'drover-task-org-read)))
      (drover-items)
      (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor"))
      (cl-letf (((symbol-function 'drover-task-org-read)
                 (lambda (marker) (cl-incf reads) (funcall read marker))))
        ;; Nothing changes: looked at, nothing is read.
        (accept-process-output nil 0.3)
        (should (timerp drover-items--fresh-timer))
        (should (= reads 0))
        ;; Its heading waited: done, in its buffer, not saved.
        (drover-items-test-todo file "H-WAITING" "DONE")
        (should (drover-items-test-shows
                 '("o   1 Cache key" "v   2 Old fix" "v   3 Vendor" "o   4 Rename" "o   5 Benchmark")))
        ;; Read once, and kept: the list tells it to tools and to other hosts.
        (should (= reads 1))
        (should (eq (plist-get (nth 2 (plist-get (drover-items-list-of (drover-find 'fake "s1")) :items)) :status)
                    'done))
        (accept-process-output nil 0.3)
        (should (= reads 1))
        ;; To do again, then scheduled.
        (drover-items-test-todo file "H-WAITING" "TODO")
        (should (drover-items-test-shows
                 '("o   1 Cache key" "v   2 Old fix" "o   3 Vendor" "o   4 Rename" "o   5 Benchmark")))
        (with-current-buffer (find-buffer-visiting file)
          (goto-char (point-min))
          (re-search-forward "^\\*\\* TODO Hear from the vendor$")
          (insert "\nSCHEDULED: <2026-12-03 Thu>"))
        (should (drover-items-test-shows
                 '("o   1 Cache key" "v   2 Old fix" "s   3 Vendor" "o   4 Rename" "o   5 Benchmark")))
        ;; The heading gone from its file: its item keeps the status it had, and is looked for no more.
        (with-current-buffer (find-buffer-visiting file)
          (goto-char (point-min))
          (re-search-forward "^:ID: H-WAITING$")
          (delete-region (line-beginning-position) (line-end-position)))
        ;; Waited for: a busy machine can keep the timer from running for long.
        (should (drover-items-test-until (lambda () (not (drover-task-info-stale-p "H-WAITING")))))
        (should (equal (nth 2 (drover-items-test-lines)) "s   3 Vendor"))
        (drover-test-wait-commands)
        ;; Hidden, a list no host follows is looked at no more: the timer stops.
        (drover-items)
        (should (drover-items-test-until (lambda () (not (timerp drover-items--fresh-timer)))))
        ;; Shown again, it is again.
        (drover-items)
        (should (timerp drover-items--fresh-timer))))))

(ert-deftest drover-items-test-headings-read-a-little-at-a-time ()
  "Headings whose buffer changed are read again for a moment at a time, never all at once."
  (drover-items-test-kept-fresh
    (let* ((s1 (drover-find 'fake "s1"))
           (ids '("H-TODO" "H-STARTED" "H-WAITING" "H-SCHEDULED" "H-DONE" "H-CANCELED"))
           (reads nil)
           (read (symbol-function 'drover-task-org-read)))
      (drover-items-set s1 (mapcar (lambda (id) (list :title id :status 'open :heading id)) ids))
      (drover-items)
      (should (length= (drover-items-test-lines) 11))
      (when (timerp drover-items--fresh-timer)
        (cancel-timer drover-items--fresh-timer))
      (setq drover-items--fresh-timer nil)
      (with-current-buffer (find-buffer-visiting file)
        (goto-char (point-max))
        (insert "\n"))
      (should (seq-every-p #'drover-task-info-stale-p ids))
      ;; Each read takes longer than a look may: one is read a look.
      (cl-letf (((symbol-function 'drover-task-org-read)
                 (lambda (marker)
                   (push (float-time) reads)
                   (let ((end (+ (float-time) (* 2 drover-items-heading-budget))))
                     (while (< (float-time) end)))
                   (funcall read marker))))
        (let ((drover-items-fresh-interval 1000))
          (drover-items--keep-fresh)
          (should (length= reads 1))
          ;; The others a moment later, not an interval later.
          (should (< (- (float-time (timer--time drover-items--fresh-timer)) (float-time)) 1))
          (let ((deadline (+ (float-time) 10)))
            (while (and (seq-some #'drover-task-info-stale-p ids) (< (float-time) deadline))
              (accept-process-output nil 0.02)))
          (should-not (seq-some #'drover-task-info-stale-p ids))
          (should (length= reads 6))
          ;; All read: the next look is an interval later.
          (accept-process-output nil 0.4)
          (should (> (- (float-time (timer--time drover-items--fresh-timer)) (float-time)) 500)))))))

(ert-deftest drover-items-test-shows-the-sessions-of-an-item ()
  "The sessions serving the heading of an item show in the side list as they change.
One starting, working, ending, and archived."
  (drover-items-test-kept-fresh
    (let ((archived nil)
          (fetched 0))
      (cl-letf (((symbol-function 'drover-known-sessions)
                 (lambda (&optional live _everything) (append (or live (drover-sessions)) archived)))
                ((symbol-function 'drover-keep-fetched)
                 (lambda (kinds &optional age)
                   (when (and (equal kinds '(archived)) (null age))
                     (cl-incf fetched)))))
        (cl-flet ((serve (id &rest properties)
                    (setq drover-test-sessions
                          (append (seq-remove (lambda (session) (equal (drover-session-id session) id))
                                              drover-test-sessions)
                                  (and properties
                                       (list (apply #'drover-test-session id :engine 'handfake
                                                    :engine-id (concat "conv-" id) properties)))))
                    (drover-backend-changed 'fake id)
                    (drover-changed-now)))
          (drover-items)
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor"))
          ;; One starts on the heading.
          (drover-task-note-session '(fake . "s4") "H-WAITING")
          (serve "s4" :status 'working :updated 10.0)
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor ◐"))
          ;; It waits for the user, then ends.
          (serve "s4" :status 'waiting :updated 11.0)
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor !"))
          (serve "s4" :status 'done :updated 12.0)
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor ✓"))
          (should (= fetched 0))
          ;; Archived: listed no more, the archived sessions are fetched at once.
          (serve "s4")
          (should (= fetched 1))
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor"))
          ;; Fetched, it shows as archived.
          (setq archived (list (drover-test-session "s4" :engine 'handfake :engine-id "conv-s4"
                                                    :status 'idle :archived 13.0)))
          (drover--fetched-changed)
          (drover--schedule-changed)
          (drover-changed-now)
          (should (equal (nth 2 (drover-items-test-lines)) "x   3 Vendor ▣"))
          ;; A session of no item going fetches nothing.
          (serve "s3")
          (should (= fetched 1)))))))

(ert-deftest drover-items-test-stays-followed ()
  "The side list goes on following the user and the sessions while it lives.
Seen on 2026-11-28: one alive for days followed nothing, its list of
another session showing only once it was hidden and shown again."
  (drover-items-test-kept-fresh
    (cl-flet ((followed-p ()
                (and (memq #'drover-items--follow-soon (default-value 'post-command-hook))
                     (memq #'drover-items--follow-soon (default-value 'window-selection-change-functions))
                     (memq #'drover-items--follow-soon (default-value 'window-buffer-change-functions))
                     (memq #'drover-items--on-change drover-changed-hook)
                     t)))
      (drover-items)
      (should (followed-p))
      ;; Another buffer of its mode goes, as one made to look at the mode: it follows still.
      (with-temp-buffer
        (drover-items-mode))
      (should (followed-p))
      (switch-to-buffer other)
      (drover-items--follow-now)
      (should (equal (drover-items-test-shown) "◐ Session s2"))
      ;; What follows lost, as on that day: a drover loading over it puts it back,
      (drover-items--unwatch t)
      (should-not (followed-p))
      (drover-items--redraw-loaded)
      (should (followed-p))
      ;; hidden then too,
      (drover-items)
      (drover-items--unwatch t)
      (drover-items--redraw-loaded)
      (should (followed-p))
      ;; and so does drawing it, whatever draws it.
      (drover-items)
      (drover-items--unwatch t)
      (drover-items-set (drover-find 'fake "s2") (list (list :title "More" :status 'open)))
      (should (equal (drover-items-test-lines) '("o   1 Of s2" "o   2 More")))
      (should (followed-p))
      (switch-to-buffer drover-handoff-test-buffer)
      (drover-items--follow-now)
      (should (equal (drover-items-test-shown) "· Session s1"))
      ;; Killed, it follows nothing more.
      (kill-buffer (drover-items--buffer))
      (should-not (followed-p)))))

;;;; Lines

(ert-deftest drover-items-test-lines ()
  "One line per item, cut to the window: where it goes, its status, its number, its title, its sessions."
  (drover-items-test-with-view
    (drover-items-test-choose 3 'session)
    (drover-items-test-choose 5 'save)
    (drover-task-note-session '(fake . "s1") "H-WAITING")
    (with-current-buffer (drover-items-test-view)
      ;; A line per item: no line names the session or tells of a review, and no header line.
      (should (equal (drover-items-test-lines)
                     '("o   1 Cache key"
                       "v   2 Old fix"
                       "x + 3 Vendor ·"
                       "o   4 Rename"
                       "o ~ 5 Benchmark")))
      (should-not header-line-format)
      ;; Point is on the first item, at the start of its row.
      (should (eq (drover-items--id-at-point) 1))
      (should (= (point) (oref (drover-items--section 1) start)))
      (cl-flet ((face-at (number offset)
                  (get-text-property (+ (oref (drover-items--section number) start) offset) 'face)))
        ;; Where an item goes highlights while the session is still to be told; else it dims.
        ;; After its status, for an item that leaves alone: one that stays shows nothing there.
        (should (eq (face-at 3 2) 'opencode-setting-chosen))
        (should-not (memq (face-at 1 2) '(opencode-setting-chosen opencode-setting-inherited)))
        (should (equal (buffer-substring-no-properties (+ (oref (drover-items--section 1) start) 1)
                                                       (+ (oref (drover-items--section 1) start) 4))
                       "   "))
        ;; The status in its face, the number dimmed, a closed item's title dimmed.
        (should (eq (face-at 3 0) 'drover-items-blocked))
        (should (eq (face-at 2 0) 'drover-items-done))
        (should (eq (face-at 1 0) 'drover-items-open))
        (should (eq (face-at 1 4) 'drover-dim))
        (should (eq (face-at 2 6) 'drover-dim))
        (should-not (face-at 1 6)))
      ;; The session serving a heading shows at the end of the line, as lists draw its
      ;; status, and is named.
      (goto-char (oref (drover-items--section 3) start))
      (let ((at (1- (line-end-position))))
        (should (eq (get-text-property at 'face) 'opencode-session-status-idle))
        (should (equal (get-text-property at 'help-echo) "Session s1: Idle"))
        (should (equal (get-text-property (1- at) 'display)
                       `(space :align-to (,(1- (drover-list--line-width)))))))
      ;; A tooltip tells what the icons stand for.
      (should (equal (get-text-property (+ (point) 6) 'help-echo)
                     "3. Vendor\nblocked, goes new session, once applied")))
    ;; Narrower, every item still has one line, its title cut, its sessions kept.
    (let ((drover-list-side-window-width 20))
      (drover-items--hide-side (drover-items--side-window))
      (drover-items-set (drover-find 'fake "s1")
                        (list (list :id 4 :title "Rename every option of the list to its plain name" :status 'open)))
      (with-current-buffer (drover-items-test-view)
        (should (= (window-total-width (drover-items--side-window)) 20))
        (let ((lines (drover-items-test-lines))
              (width (drover-list--line-width)))
          (should (equal (length lines) 5))
          (should (equal (nth 2 lines) "x + 3 Vendor ·"))
          (should (string-match-p "\\`o   4 Rename .*…\\'" (nth 3 lines)))
          (dolist (line lines)
            (should (<= (string-width line) width))))
        ;; An archived session shows the archive's glyph; more than three, how many more.
        (cl-letf (((symbol-function 'drover-items-heading-sessions)
                   (lambda (item)
                     (and (eql (plist-get item :id) 3)
                          (list (drover-test-session "a" :status 'working)
                                (drover-test-session "b" :status 'waiting)
                                (drover-test-session "c" :status 'idle :archived 1.0)
                                (drover-test-session "d" :status 'idle))))))
          (revert-buffer)
          (should (equal (nth 2 (drover-items-test-lines)) "x + 3 Vendor ◐!▣+1"))
          (goto-char (oref (drover-items--section 3) start))
          ;; Each glyph tells its session and how it stands; an archived one is dimmed.
          (let ((archived (- (line-end-position) 3)))
            (should (equal (buffer-substring-no-properties archived (1+ archived)) "▣"))
            (should (equal (get-text-property archived 'help-echo) "Session c: archived"))
            (should (eq (get-text-property archived 'face) 'opencode-session-archived))
            (should (eq (face-attribute 'opencode-session-archived :inherit) 'shadow))
            (should (equal (get-text-property (- archived 2) 'help-echo) "Session a: Working")))
          ;; Its details tell each in words too, an archived one dimmed.
          (magit-section-toggle (drover-items--section 3))
          (let ((details (member "x + 3 Vendor ◐!▣+1" (drover-items-test-lines))))
            ;; In a window too narrow for both, the title goes under how it stands.
            (should (equal (seq-subseq (member " ◐ working ·" details) 0 2) '(" ◐ working ·" " Session a")))
            (should (equal (seq-subseq (member " ▣ archived ·" details) 0 2) '(" ▣ archived ·" " Session c")))
            (search-forward "Session c")
            (should (eq (get-text-property (match-beginning 0) 'face) 'drover-dim))
            (search-backward "Session a")
            (should-not (eq (get-text-property (point) 'face) 'drover-dim))))))))

(ert-deftest drover-items-test-quoted ()
  "Quoting from the side list quotes items, whole and once, under the link of their session."
  (drover-items-test-with-view
    (drover-task-note-session '(fake . "s1") "H-WAITING")
    (drover-items-test-choose 3 'session)
    (let ((session (drover-find 'fake "s1")))
      (with-current-buffer (drover-items-test-view)
        (should (eq drover-prompt-quote-function #'drover-items--quote-region))
        (cl-flet ((start (number) (oref (drover-items--section number) start))
                  (end (number) (oref (drover-items--section number) end)))
          (let ((first "- Item 1, open: Cache key\n  Link: [[https://example.com/cache][the bug]]\n  Next: Measure it")
                (third (concat "- Item 3, blocked: Vendor\n  Heading: [[id:H-WAITING][Hear from the vendor]]\n  Goes: new session\n"
                               "  Sessions: [[agent-session:handfake/conv-1][Session s1]] (idle)"))
                (fourth "- Item 4, open: Rename")
                (fifth "- Item 5, open: Benchmark\n  Note: Later on")
                (header "From agent session [[agent-session:handfake/conv-1][Session s1]]:\n"))
            ;; A region inside one item, its line alone or its details too, quotes that item.
            (should (equal (drover-items--quote-region (+ (start 1) 2) (+ (start 1) 5))
                           (concat header first "\n\n")))
            (magit-section-toggle (drover-items--section 3))
            (magit-section-toggle (drover-items--section 5))
            (should (equal (drover-items--quote-region (+ (start 3) 20) (- (end 3) 5))
                           (concat header third "\n\n")))
            ;; Across three items, two of them showing their details, ending in the middle of the
            ;; last: each whole, once, in the list's order, nothing of the lines the window drew.
            (let ((quote (drover-items--quote-region (start 3) (- (end 5) 4))))
              (should (equal quote (concat header third "\n" fourth "\n" fifth "\n\n")))
              (should-not (string-search "Status\n" quote))
              (should-not (string-search "…" quote)))
            ;; From the start of a row to the start of another, both, as the rows highlighted.
            (should (equal (drover-items--quote-region (start 4) (start 5))
                           (concat header fourth "\n" fifth "\n\n")))
            ;; As drover's prompt quotes it, the region active or the line at point.
            (let ((quoted nil))
              (cl-letf (((symbol-function 'drover-prompt--add)
                         (lambda (text &rest _) (push text quoted))))
                (goto-char (start 1))
                (drover-prompt-add-context)
                (should (equal (car quoted) (concat header first "\n\n")))
                (let ((transient-mark-mode t))
                  (set-mark (start 3))
                  (goto-char (start 5))
                  (activate-mark)
                  (drover-prompt-add-context)
                  (deactivate-mark))
                (should (equal (car quoted) (concat header third "\n" fourth "\n" fifth "\n\n")))))
            ;; The same text as the list's own function writes, for the table of a session's buffer.
            (let ((list (drover-items-list-of session)))
              (should (equal (drover-items--quote-region (start 1) (start 1))
                             (drover-items-quote session list (seq-take (plist-get list :items) 1))))
              ;; A session gone since is named by the title its list keeps.
              (should (string-prefix-p "From agent session \"Session s1\":\n- Item 2, done: Old fix\n"
                                       (drover-items-quote nil list (list (nth 1 (plist-get list :items)))))))))))))

(ert-deftest drover-items-test-told-once ()
  "A quote and the details tell each thing once: a link to the item's own heading is that heading.
The user quoted an item whose link was its heading and whose session
had taken it: Link and Heading named the same heading, Goes and
Sessions the same session."
  (drover-items-test-with-view
    (let ((own (list :id 7 :title "Vendor" :status 'open :heading "H-WAITING"
                     :link '("id:H-WAITING" . "the vendor")))
          (other (list :id 8 :title "Vendor" :status 'open :heading "H-WAITING"
                       :link '("id:H-TODO" . "the fix")))
          (unread (list :id 9 :title "Gone" :status 'open :heading "H-NOWHERE"
                        :link '("id:h-nowhere" . "the old heading"))))
      (should (equal (drover-items--quote-item own)
                     "- Item 7, blocked: Vendor\n  Heading: [[id:H-WAITING][Hear from the vendor]]"))
      ;; A link to something else than its heading is told beside it.
      (should (equal (drover-items--quote-item other)
                     (concat "- Item 8, blocked: Vendor\n  Link: [[id:H-TODO][the fix]]\n"
                             "  Heading: [[id:H-WAITING][Hear from the vendor]]")))
      ;; A heading not read yet is named by the link's text, whatever the case of its ID.
      (should (equal (drover-items--quote-item unread)
                     "- Item 9, open: Gone\n  Heading: [[id:H-NOWHERE][the old heading]]"))
      ;; The details alike.
      (should-not (assoc "Link" (drover-items--details own t)))
      (should (equal (nth 1 (assoc "Heading" (drover-items--details own t))) "Hear from the vendor"))
      (should (equal (nth 1 (assoc "Link" (drover-items--details other t))) "the fix\nid:H-TODO"))
      (should (equal (nth 1 (assoc "Heading" (drover-items--details unread t))) "the old heading, not found")))))

(ert-deftest drover-items-test-open-session ()
  "o opens the session working on the item at point, where the user works.
With several, it asks which, the one that took the item first; one
drover lists no more opens by its conversation."
  (drover-items-test-with-view
    (drover-handoff-test-sessions "s1" "s2")
    (drover-task-note-session '(fake . "s1") "H-WAITING")
    (with-current-buffer (drover-items-test-view)
      (cl-flet ((open-on (number)
                  ;; Opening selects the window where the user works, and its buffer.
                  (with-current-buffer (drover-items-test-view)
                    (goto-char (oref (drover-items--section number) start))
                    (drover-items-open-session))))
        ;; The one session serving its heading opens, without a question.
        (setq drover-test-calls nil)
        (cl-letf (((symbol-function 'drover-read-session) (lambda (&rest _) (error "Asked"))))
          (open-on 3))
        (should (equal (car drover-test-calls) '(:open "s1" nil)))
        (should-not (eq (selected-window) (drover-items--side-window)))
        ;; An item no session works on says so.
        (should-error (open-on 4) :type 'user-error)
        ;; Another session took it, and s1 serves its heading: asked, the one that took it first.
        (drover-items-set (drover-find 'fake "s1")
                          (list (list :id 3 :session (drover-items-session-of (drover-find 'fake "s2")))))
        (let ((offered nil))
          (setq drover-test-calls nil)
          (cl-letf (((symbol-function 'drover-read-session)
                     (lambda (_prompt sessions)
                       (setq offered (mapcar #'drover-session-id sessions))
                       (cadr sessions))))
            (open-on 3))
          (should (equal offered '("s2" "s1")))
          (should (equal (car drover-test-calls) '(:open "s1" nil))))
        ;; One drover lists no more opens by its conversation, as its link does.
        (drover-items-set (drover-find 'fake "s1")
                          (list (list :id 1 :session (list :engine 'handfake :id "conv-gone" :title "Gone"))))
        (let ((opened nil))
          (cl-letf (((symbol-function 'drover-links-open) (lambda (conversation &rest _) (setq opened conversation))))
            (open-on 1))
          (should (equal opened '(:engine handfake :id "conv-gone" :host nil))))))))

(ert-deftest drover-items-test-turned-from-a-session ()
  "Where an item goes is turned for a session, wherever its list shows, and the table tells it."
  (drover-items-test-with-view
    (let* ((session (drover-find 'fake "s1"))
           (inhibit-message t))
      (drover-items-test-view)
      (should (eq (drover-items-turn session 4 1) 'subagent))
      (should (eq (alist-get 4 (drover-items-test-goes)) 'subagent))
      (should (eq (drover-items-turn session 4 -2) 'save))
      ;; One done goes nowhere; one the list does not hold is refused.
      (should-not (drover-items-turn session 2 1))
      (should-not (alist-get 2 (drover-items-test-goes)))
      (should-error (drover-items-turn session 99 1) :type 'user-error)
      ;; The side list shows it at once, after the status; the table too, for an item that leaves alone.
      (should (equal (nth 3 (drover-items-test-lines)) "o ~ 4 Rename"))
      (let ((rows (split-string (drover-items-table (plist-get (drover-items-list-of session) :items)) "\n")))
        (should (string-prefix-p "| 4 | o open ~ | Rename |" (nth 5 rows)))
        (should (string-prefix-p "| 1 | o open | " (nth 2 rows)))
        (should (string-prefix-p "| 2 | v done | " (nth 3 rows)))))))

(ert-deftest drover-items-test-status-icons ()
  "The icons of statuses are those of the user's own lists by default, wherever a list shows."
  (should (equal (eval (car (get 'drover-items-status-icons 'standard-value)) t)
                 '((open . "\U000F0054") (blocked . "\uf071") (scheduled . "\U000F0954")
                   (done . "\U000F05E0") (decided . "\U000F05E0"))))
  ;; Every status has one, a single character.
  (let ((drover-items-status-icons (eval (car (get 'drover-items-status-icons 'standard-value)) t)))
    (dolist (status drover-items-statuses)
      (should (length= (alist-get status drover-items-status-icons) 1)))
    ;; The table and the side list draw the same.
    (should (equal (drover-items--table-row (list :id 3 :title "Rotate the keys" :status 'scheduled))
                   "| 3 | \U000F0954 scheduled | Rotate the keys |  |"))
    (should (equal (substring-no-properties (drover-items--status-glyph 'blocked)) "\uf071"))))

(ert-deftest drover-items-test-status-faces ()
  "Each status has a face of its own, of the theme's colours, on its icon wherever Emacs draws it."
  (let ((faces '((open drover-items-open warning) (blocked drover-items-blocked error)
                 (scheduled drover-items-scheduled success) (done drover-items-done success)
                 (decided drover-items-decided success))))
    (should (equal (mapcar #'car faces) drover-items-statuses))
    (pcase-dolist (`(,status ,face ,theme) faces)
      (should (facep face))
      (should (eq (face-attribute face :inherit) theme))
      (should (eq (drover-items--status-face status) face))
      ;; In the side list, on the icon.
      (should (eq (get-text-property 0 'face (drover-items--status-glyph status)) face)))
    ;; In the table shown in Emacs, on the icon alone, which opencode.el keeps over Markdown's
    ;; face of a cell; the table a tool answers, and a terminal prints, is plain.
    (let* ((drover-items-status-icons '((open . "o") (blocked . "x") (scheduled . "s") (done . "v") (decided . "d")))
           (drover-items-destination-icons '((keep . "=") (subagent . "@") (session . "+") (fork . "Y") (save . "~")))
           (drover-items--serving (make-hash-table :test #'equal))
           (items (seq-map-indexed (lambda (status index)
                                     (list :id (1+ index) :title (format "Item %s" status) :status status
                                           :goes (and (eq status 'open) 'fork)))
                                   drover-items-statuses))
           (plain (drover-items-table items))
           (table (drover-items-table items t)))
      (should (equal (substring-no-properties table) plain))
      (should-not (text-property-not-all 0 (length plain) 'face nil plain))
      (pcase-dolist (`(,status ,face ,_theme) faces)
        (let ((at (string-search (format "| %s %s" (alist-get status drover-items-status-icons) status) table)))
          (should at)
          (dolist (property '(face font-lock-face opencode-face))
            (should (eq (get-text-property (+ at 2) property table) face))
            ;; The word after it, and the icon of where it goes, are the cell's own.
            (should-not (get-text-property (+ at 4) property table)))))
      (should (string-search "| 1 | o open Y |" plain)))))

(ert-deftest drover-items-test-details ()
  "TAB shows the details of an item under its line: what its line cuts or leaves out."
  (drover-items-test-with-view
    (drover-task-note-session '(fake . "s1") "H-WAITING")
    (drover-items-test-choose 3 'fork)
    (let ((list (drover-items-list-of (drover-find 'fake "s1"))))
      (setf (plist-get (nth 2 (plist-get list :items)) :place)
            (list :uri "org-id://PLACE-DROVER" :name "work.org/Projects/Drover" :file file :id "PLACE-DROVER")))
    (with-current-buffer (drover-items-test-view)
      (should (eq (keymap-lookup nil "TAB") #'magit-section-toggle))
      ;; Hidden until asked for.
      (should (equal (length (drover-items-test-lines)) 5))
      ;; The first item: its status and where it goes in words, its next step, its link.
      (magit-section-toggle (drover-items--section 1))
      (should (equal (seq-subseq (drover-items-test-lines) 0 11)
                     '("o   1 Cache key"
                       " Status" " open"
                       " Goes" " here"
                       " Next" " Measure it"
                       " Link" " the bug" " https://example.com/cache"
                       "v   2 Old fix")))
      ;; Its status in words is in the face of its status, as its icon.
      (save-excursion
        (goto-char (oref (drover-items--section 1) content))
        (search-forward " open")
        (should (eq (get-text-property (1- (point)) 'face) 'drover-items-open)))
      ;; Under its title, labels dimmed.
      (goto-char (oref (drover-items--section 1) content))
      (should (equal (get-text-property (1+ (point)) 'display) '(space :align-to (6))))
      (should (eq (get-text-property (+ (point) 2) 'face) 'drover-dim))
      ;; Hidden again.
      (magit-section-toggle (drover-items--section 1))
      (should (equal (length (drover-items-test-lines)) 5))
      ;; Its note, on its lines.
      (magit-section-toggle (drover-items--section 5))
      (should (equal (last (drover-items-test-lines) 3) '(" Note" " Later" " on")))
      ;; Its heading, the sessions serving it, and the place of its heading.
      (magit-section-toggle (drover-items--section 3))
      (should (equal (seq-subseq (member "x Y 3 Vendor ·" (drover-items-test-lines)) 1 11)
                     '(" Status" " blocked"
                       " Goes" " fork, once applied"
                       " Heading" " Hear from the vendor"
                       " Session" " · idle · Session s1"
                       " Place" " work.org/Projects/Drover")))
      ;; Drawn again, what showed shows still, and point stays on its item.
      (goto-char (oref (drover-items--section 3) start))
      (revert-buffer)
      (should (eq (drover-items--id-at-point) 3))
      (should-not (oref (drover-items--section 3) hidden))
      (should-not (oref (drover-items--section 5) hidden))
      (should (oref (drover-items--section 1) hidden))
      ;; A title its line cuts is told whole, wrapped.
      (drover-items-set (drover-find 'fake "s1")
                        (list (list :id 4 :title "Rename every option of the list to its plain name" :status 'open)))
      (should-not (member " Title" (drover-items-test-lines)))
      (magit-section-toggle (drover-items--section 4))
      (should (equal (seq-subseq (member " Title" (drover-items-test-lines)) 1 3)
                     '(" Rename every option of the" " list to its plain name"))))))

(ert-deftest drover-items-test-session-field ()
  "An item records the session working on it, given by its key or its link, and tells it as its session."
  (drover-test-with-engines
    (drover-test-register-engine 'fake :directory #'ignore)
    (drover-items-test-with-tools
      (let* ((answer (drover-items-test-set
                      '(((title . "By key") (status . "open") (session . "fake/other"))
                        ((title . "By link") (status . "open") (session . "[[agent-session:fake/conv-other][The other]]"))
                        ((title . "By none") (status . "open")))
                      nil :json-false))
             (items (drover-items-test-items answer)))
        ;; Kept as its conversation, whatever named it, and told with its status, though no heading tells it.
        (dolist (number '(1 2))
          (let ((item (alist-get number items)))
            (should (equal (alist-get 'session item) "agent-session:fake/conv-other"))
            (should-not (alist-get 'heading item))
            (pcase-let ((`(,session) (alist-get 'sessions item)))
              (should (equal (alist-get 'key session) "fake/other"))
              (should (equal (alist-get 'link session) "agent-session:fake/conv-other"))
              (should (equal (alist-get 'title session) "Session other"))
              (should (equal (alist-get 'status session) "idle")))))
        (should-not (alist-get 'session (alist-get 3 items)))
        (should-not (alist-get 'sessions (alist-get 3 items))))
      ;; Its status is the session's now.
      (setq drover-test-sessions
            (list (car drover-test-sessions)
                  (drover-test-session "other" :engine 'fake :engine-id "conv-other" :status 'working)))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (let ((session (car (alist-get 'sessions (alist-get 1 (drover-items-test-items
                                                             (drover-anvil-test-json (drover-anvil--tool-items))))))))
        (should (equal (alist-get 'status session) "working")))
      ;; Kept in the file, read again.
      (let ((key (drover-items--key (drover-index-session '(fake . "me")))))
        (setq drover-items--table nil)
        (should (equal (plist-get (drover-items--find (drover-items--list key) 1) :session)
                       '(:engine fake :id "conv-other" :host nil :title "Session other"))))
      ;; A session drover does not know is refused, named; nothing is kept.
      (let ((why (drover-items-test-refusal '(((id . 3) (title . "By none") (status . "open") (session . "fake/nobody"))
                                              ((title . "Made up") (status . "open")
                                               (session . "agent-session:fake/conv-nobody"))
                                              ((title . "No text") (status . "open") (session . 7))))))
        (should (string-search "#1 \"By none\" names a session drover does not know, fake/nobody: give the key or the link of a session, as drover-sessions tells them" why))
        (should (string-search "#2 \"Made up\" names a session drover does not know, agent-session:fake/conv-nobody" why))
        (should (string-search "#3 \"No text\" has a session that is no text" why)))
      ;; Given empty, it is cleared; left out, it stays.
      (let ((items (drover-items-test-items
                    (drover-items-test-set '(((id . 1) (title . "By key") (status . "open") (session . ""))
                                             ((id . 2) (title . "By link, renamed") (status . "blocked")))
                                           nil :json-false))))
        (should-not (alist-get 'session (alist-get 1 items)))
        (should-not (alist-get 'sessions (alist-get 1 items)))
        (should (equal (alist-get 'session (alist-get 2 items)) "agent-session:fake/conv-other"))
        ;; An item a session took went there, which nobody chose; without one, it stays.
        (should (equal (alist-get 'goes (alist-get 2 items)) "taken"))
        (should (equal (alist-get 'chosen_by (alist-get 2 items)) "handoff"))
        (should (equal (alist-get 'goes (alist-get 1 items)) "keep"))
        (should (equal (alist-get 'chosen_by (alist-get 1 items)) "default")))
      ;; A session gone since is still told, by the title it had, as archived.
      (setq drover-test-sessions (list (car drover-test-sessions)))
      (drover-backend-changed 'fake)
      (drover-changed-now)
      (pcase-let ((`(,session) (alist-get 'sessions (alist-get 2 (drover-items-test-items
                                                                 (drover-anvil-test-json (drover-anvil--tool-items)))))))
        (should (equal (alist-get 'title session) "Session other"))
        (should (eq (alist-get 'archived session) t))
        (should-not (alist-get 'key session))))))

(ert-deftest drover-items-test-handed-over-with-a-heading ()
  "A piece whose item has a heading is tracked by the heading: its session serves it, and no heading is written."
  (drover-items-test-with-view
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (let ((org (with-current-buffer (find-buffer-visiting file) (buffer-string))))
        (setq drover-handoff-test-model "3")
        (drover-handoff-over (list (cons s1 "The vendor never answered.")) s2 "Session s2")
        (should (drover-handoff-test-wait (lambda () (drover-handoff-test-notices s1))))
        ;; The titles of the items not done, with their numbers, are what the model is given.
        (should (string-prefix-p "Items:\n1. Cache key\n3. Vendor\n4. Rename\n5. Benchmark\n\nPiece:\n"
                                 (car (car drover-handoff-test-model-asked))))
        (let ((item (drover-items--find (drover-items-list-of s1) 3)))
          ;; The session is linked to the heading as its task, and the item records it too:
          ;; it tells where it went, whatever else serves its heading.
          (should (equal (drover-items-session-link (plist-get item :session)) "agent-session:handfake/conv-2"))
          (should (eq (drover-items-goes item) 'taken))
          (should (equal (plist-get item :heading) "H-WAITING"))
          (should (equal (drover-task-id-of (drover-index-session '(fake . "s2"))) "H-WAITING"))
          (should (equal (mapcar #'drover-session-key (drover-items-sessions item)) '((fake . "s2")))))
        ;; Drover wrote no heading, and nothing on the one it has.
        (should (equal (with-current-buffer (find-buffer-visiting file) (buffer-string)) org))
        (should-not (buffer-modified-p (find-buffer-visiting file)))
        (should (length= (plist-get (drover-items-list-of s1) :items) 5))
        (should (equal (drover-handoff-test-notices s1)
                       '("The user handed item 3 of this session's list, \"Vendor\", off to another session: [[agent-session:handfake/conv-2][Session s2]].  This notice needs no reply.")))
        (should (equal (car drover-handoff-test-messages)
                       "Session s1 is told that item 3, Vendor, went to Session s2"))
        ;; The side list shows that another session took it, after its status, and the session
        ;; at the end of the item's line.
        (with-current-buffer (drover-items-test-view)
          (should (member "x > 3 Vendor ·" (drover-items-test-lines))))
        ;; A piece of an item without a heading: the item records the session, shown alike.
        (setq drover-handoff-test-model "1")
        (drover-handoff-over (list (cons s1 "The cache key ignores the host.")) s2 "Session s2")
        (should (drover-handoff-test-wait (lambda () (length= (drover-handoff-test-notices s1) 2))))
        (should (equal (drover-items-session-link
                        (plist-get (drover-items--find (drover-items-list-of s1) 1) :session))
                       "agent-session:handfake/conv-2"))
        (let ((item (drover-items--find (drover-items-list-of s1) 1)))
          ;; It went to that session: nobody chose so, and nothing is left to tell its session.
          (should-not (plist-get item :goes))
          (should (eq (drover-items-goes item) 'taken))
          (should (eq (drover-items-chosen-by item) 'handoff))
          (should (equal (drover-session-key (drover-items-taker item)) '(fake . "s2")))
          (should-not (drover-items--to-send-p item))
          (should (equal (drover-items--goes-words item) "another session: Session s2"))
          ;; A prompt quoting the item names the session it went to once, among its sessions,
          ;; telling it took the item, rather than where the item goes too.
          (let ((quote (drover-items--quote-item item)))
            (should (string-search "  Sessions: [[agent-session:handfake/conv-2][Session s2]] (idle, took it)\n" quote))
            (should-not (string-search "Goes:" quote)))
          ;; One the user sends elsewhere since goes where the user says; said to stay, it is
          ;; still with the session that took it.
          (should (eq (drover-items--turned item 1) 'subagent))
          (should (eq (drover-items-goes (append (list :goes 'fork) item)) 'fork))
          (should (eq (drover-items-goes (append (list :goes 'keep) item)) 'taken))
          (should (equal (drover-items--turned-label item 'keep) "another session"))
          ;; Done, it goes nowhere.
          (should-not (drover-items-goes (append (list :status 'done) item))))
        ;; An item no session took stays.
        (let ((item (drover-items--find (drover-items-list-of s1) 4)))
          (should (eq (drover-items-goes item) 'keep))
          (should (eq (drover-items-chosen-by item) 'default))
          (should-not (drover-items-taker item)))
        (with-current-buffer (drover-items-test-view)
          (should (member "o > 1 Cache key ·" (drover-items-test-lines)))
          (goto-char (oref (drover-items--section 1) start))
          ;; Its icon is dim: applying tells its session nothing of it.
          (search-forward ">" (line-end-position))
          (should (eq (get-text-property (1- (point)) 'face) 'opencode-setting-inherited))
          (let ((at (1- (line-end-position))))
            (should (eq (get-text-property at 'face) 'opencode-session-status-idle))
            (should (equal (get-text-property at 'help-echo) "Session s2: Idle")))
          ;; Its details name the session it went to once, telling it took the item, and no
          ;; place it goes.
          (magit-section-toggle (drover-items--section 1))
          (should-not (member " Goes" (drover-items-test-lines)))
          (should (equal (seq-subseq (member " Link" (drover-items-test-lines)) 3 5)
                         '(" Session" " · idle, took it · Session s2"))))
        ;; Its glyph follows the session's status.
        (setq drover-test-sessions
              (list s1 (drover-test-session "s2" :status 'working :engine 'handfake :engine-id "conv-2")))
        (drover-backend-changed 'fake)
        (drover-changed-now)
        (with-current-buffer (drover-items-test-view)
          (should (member "o > 1 Cache key ◐" (drover-items-test-lines))))))))

(ert-deftest drover-items-test-handed-over-model-silent ()
  "A cheap model that never answers holds nothing back: the piece becomes an item, past its time."
  (drover-items-test-with-view
    (pcase-let ((`(,s1 ,s2) (drover-handoff-test-sessions "s1" "s2")))
      (let ((drover-items-match-timeout 0.3)
            (cancelled nil)
            (kept nil))
        (cl-letf (((symbol-function 'drover-cheap-generate)
                   (lambda (&rest _) (lambda () (setq cancelled t)))))
          (drover-items-hand-over s1 "The parser drops commas." (drover-items-session-of s2)
                                  (lambda (result) (setq kept result)))
          ;; Nothing is waited for.
          (should-not kept)
          (should (drover-handoff-test-wait (lambda () kept) 5)))
        (should cancelled)
        (should (equal kept '(:number 6 :title "The parser drops commas." :added t)))
        (should (equal (plist-get (drover-items--find (drover-items-list-of s1) 6) :session)
                       '(:engine handfake :id "conv-2" :host nil :title "Session s2")))
        ;; A long list keeps a piece more, as any: no list is full.
        (drover-items-set s1 (mapcar (lambda (number) (list :title (format "More %d" number) :status 'done))
                                     (number-sequence 1 300)))
        (should (equal (drover-items--handed-over-result s1 s2)
                       '(:number 307 :title "One more piece." :added t)))
        (should (length= (plist-get (drover-items-list-of s1) :items) 307))
        ;; And the side list shows each item of it.
        (with-current-buffer (drover-items-test-view)
          (should (drover-items-test-until (lambda () (length= (drover-items-test-lines) 307))))
          (should (equal (car (last (drover-items-test-lines))) "o > 307 One more piece. ·")))))))

(ert-deftest drover-items-test-work-through ()
  "t in the side list has the session shown list its items, then work through them."
  (drover-items-test-with-view
    (with-current-buffer (drover-items-test-view)
      (should (eq (keymap-lookup nil "t") #'drover-items-work-through))
      (let ((chained nil)
            (shown (drover-session-at-point)))
        (cl-letf (((symbol-function 'drover-schedule-chain)
                   (lambda (session prompts) (push (list session prompts) chained))))
          (call-interactively #'drover-items-work-through))
        (should (equal chained (list (list shown '("/threads" "/turns")))))))
    (should (eq (keymap-lookup drover-session-map "t") #'drover-items-work-through))))

(ert-deftest drover-items-test-work-through-buries ()
  "t from the side list hands the session its turn once its chain is queued.
Its buffer is buried as its auto-bury says, as a prompt sent buries it,
and the side list stays."
  (dolist (auto-bury '(t nil))
    (drover-items-test-with-view
      (let* ((drover-bury-handed-off t)
             (handed nil)
             (drover-handed-off-functions
              (list (lambda (session _buffers how origin)
                      (push (list (drover-session-id session) how origin) handed))))
             (main (selected-window))
             (before (get-buffer-create "*before working through*")))
        (unwind-protect
            (progn
              (switch-to-buffer before)
              (switch-to-buffer drover-handoff-test-buffer)
              (drover-set-auto-bury (drover-find 'fake "s1") auto-bury)
              (let ((side (drover-items-test-view)))
                (call-interactively #'drover-items-work-through)
                (should (equal (drover-handoff-test-take) "/threads"))
                (should (drover-handoff-test-wait (lambda () handed) 2))
                (should (equal handed '(("s1" prompt drover))))
                (should (eq (window-buffer main) (if auto-bury before drover-handoff-test-buffer)))
                (should (eq (window-buffer (drover-items--side-window)) side))))
          (kill-buffer before))))))

(ert-deftest drover-items-test-wrap-up-buries ()
  "Z from the side list buries the session's buffer, and the side list stays."
  (drover-items-test-with-view
    (let* ((drover-bury-handed-off t)
           (drover-wrap-up--table (drover-wrap-up--table-make :loaded t))
           (main (selected-window))
           (before (get-buffer-create "*before wrapping up*")))
      (unwind-protect
          (progn
            (switch-to-buffer before)
            (switch-to-buffer drover-handoff-test-buffer)
            (let ((side (drover-items-test-view)))
              (cl-letf (((symbol-function 'drover-wrap-up--begin) #'ignore))
                (drover-wrap-up (drover-session-at-point)))
              (should (drover-handoff-test-wait (lambda () (eq (window-buffer main) before)) 2))
              (should (eq (window-buffer (drover-items--side-window)) side))))
        (kill-buffer before)))))

(ert-deftest drover-items-test-views-show-no-session ()
  "A view about a session beside its conversation does not count as showing it."
  (drover-items-test-with-view
    (let ((session (drover-find 'fake "s1")))
      (should (drover-window-shows-session-p (selected-window) session))
      (dolist (mode '(drover-items-mode drover-attempts-mode drover-remote-attempts-mode drover-review-mode))
        (with-temp-buffer
          (funcall mode)
          (setq-local drover-session-at-point-function (lambda () session))
          (set-window-buffer nil (current-buffer))
          (should (equal (drover-session-key (drover-session-at-point)) (drover-session-key session)))
          (should-not (drover-window-shows-session-p (selected-window) session)))))))

(ert-deftest drover-items-test-work-through-keeps-waiting ()
  "t buries nothing while the session or a subagent of it waits for the user.
The chain waits behind the request, which stays in sight.  A chain
refused, here or by the session's host, buries nothing either; one its
host accepts gives the session its turn back."
  (drover-handoff-test-with
    (let* ((drover-bury-handed-off t)
           (handed nil)
           (drover-handed-off-functions
            (list (lambda (session _buffers how _origin) (push (cons (drover-session-id session) how) handed))))
           (threads (lambda ()
                      (seq-count (lambda (job) (equal (plist-get job :prompt) "/threads")) (drover-schedule--jobs)))))
      (cl-flet ((work-through (&optional refused)
                  (setq handed nil)
                  (if refused
                      (should-error (call-interactively #'drover-items-work-through) :type 'user-error)
                    (call-interactively #'drover-items-work-through))
                  ;; Long enough for a handoff noted to be told, and its buffer buried.
                  (drover-handoff-test-wait (lambda () handed) 0.2)))
        (save-window-excursion
          (switch-to-buffer drover-handoff-test-buffer)
          (drover-handoff-test-session :status 'waiting :requests '((:kind question :summary "Which?")))
          (work-through)
          (should (= (funcall threads) 1))
          (should-not handed)
          (should (eq (window-buffer) drover-handoff-test-buffer))
          ;; A subagent asks, answered from its parent's buffer.
          (setq drover-test-sessions
                (list (drover-test-session "s1" :status 'working :engine 'handfake :engine-id "conv-1"
                                           :directory temporary-file-directory)
                      (drover-test-session "s2" :status 'waiting :parent "s1"
                                           :requests '((:kind permission :summary "rm -rf build"))
                                           :engine 'handfake :engine-id "conv-2"
                                           :directory temporary-file-directory)))
          (drover-backend-changed 'fake)
          (drover-changed-now)
          (should (equal (drover-session-id (drover-session-to-answer (drover-find 'fake "s1"))) "s2"))
          (work-through)
          (should (= (funcall threads) 2))
          (should-not handed)
          (should (eq (window-buffer) drover-handoff-test-buffer))
          (drover-handoff-test-session :status 'working)
          (cl-letf (((symbol-function 'drover-schedule-chain) (lambda (&rest _) (user-error "Refused"))))
            (work-through t))
          (should-not handed)
          (should (eq (window-buffer) drover-handoff-test-buffer))
          ;; Of another host, as its host answers.
          (drover-handoff-test-session :status 'working :host "core")
          (cl-letf (((symbol-function 'drover-remote-schedule-target)
                     (lambda (session) (list :host "core" :session session :title "Session s1")))
                    ((symbol-function 'drover-remote-schedule-now)
                     (lambda (&rest _) (user-error "Session s1: core grants read access only"))))
            (work-through t)
            (should-not handed)
            (should (eq (window-buffer) drover-handoff-test-buffer)))
          (cl-letf (((symbol-function 'drover-remote-schedule-target)
                     (lambda (session) (list :host "core" :session session :title "Session s1")))
                    ((symbol-function 'drover-remote-schedule-now)
                     (lambda (_session _when text &rest _) (list :host "core" :title "Session s1" :prompt text))))
            (work-through))
          (should (equal handed '(("s1" . prompt))))
          (should-not (eq (window-buffer) drover-handoff-test-buffer)))))))

(ert-deftest drover-items-test-moves-and-choices ()
  "Keys move between items; left and right change where one goes, a subagent among the places."
  (drover-items-test-with-view
    (with-current-buffer (drover-items-test-view)
      (dolist (binding '(("n" . drover-items-next) ("p" . drover-items-previous)
                         ("<right>" . drover-items-goes-next) ("<left>" . drover-items-goes-previous)
                         ("RET" . drover-items-follow) ("C-c C-c" . drover-items-apply-or-send)
                         ("g" . revert-buffer) ("q" . drover-items-quit)))
        (should (eq (keymap-lookup nil (car binding)) (cdr binding))))
      (should (eq (drover-items--id-at-point) 1))
      (drover-items-next)
      (should (eq (drover-items--id-at-point) 2))
      (drover-items-next 2)
      (should (eq (drover-items--id-at-point) 4))
      (drover-items-previous)
      (should (eq (drover-items--id-at-point) 3))
      ;; Past the ends, it stays.
      (drover-items-next 5)
      (should (eq (drover-items--id-at-point) 3))
      (drover-items-previous 4)
      (should (eq (drover-items--id-at-point) 3))
      ;; The first line is the first item: no line above it is out of reach.
      (drover-items-previous 2)
      (should (eq (drover-items--id-at-point) 1))
      (should (= (point) (point-min)))
      (should (drover-list--row-start-p (point)))
      (drover-items-next 2)
      (should (eq (drover-items--id-at-point) 3))
      ;; From item 4, here: a subagent, a new session, a fork, later, here again.
      (drover-items-next)
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) messages))))
          (dolist (goes '(subagent session fork save keep subagent))
            (drover-items-goes-next)
            (should (eq (alist-get 4 (drover-items-test-goes)) goes))
            (should (eq (drover-items--id-at-point) 4)))
          (should (equal (reverse messages)
                         '("Item 4 goes subagent" "Item 4 goes new session" "Item 4 goes fork" "Item 4 goes later"
                           "Item 4 goes here" "Item 4 goes subagent")))
          (dolist (goes '(keep save fork session))
            (drover-items-goes-previous)
            (should (eq (alist-get 4 (drover-items-test-goes)) goes)))))
      ;; Each place has its icon, the choice kept as it is made.
      (should (string-prefix-p "o + 4 Rename" (nth 3 (drover-items-test-lines))))
      (drover-items-goes-previous)
      (should (string-prefix-p "o @ 4 Rename" (nth 3 (drover-items-test-lines))))
      (should (eq (get-text-property (+ (point) 2) 'face) 'opencode-setting-chosen))
      ;; Done, it goes nowhere.
      (goto-char (oref (drover-items--section 2) start))
      (let ((messages nil))
        (cl-letf (((symbol-function 'message)
                   (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) messages))))
          (drover-items-goes-next)
          (drover-items-goes-previous))
        (should (equal messages '("Item 2 is done: it goes nowhere" "Item 2 is done: it goes nowhere"))))
      (should-not (alist-get 2 (drover-items-test-goes)))
      ;; A heading done in Org takes its item out of where it went.
      (drover-items-test-choose 3 'fork)
      (with-current-buffer (find-buffer-visiting file)
        (goto-char (point-min))
        (search-forward "WAITING Hear from the vendor")
        (org-todo "CANCELED"))
      (revert-buffer)
      (should-not (alist-get 3 (drover-items-test-goes)))
      (should (equal (nth 2 (drover-items-test-lines)) "d   3 Vendor"))
      ;; Hidden and shown again, and after a restart, the choices are there.
      (drover-items-quit)
      (should-not (drover-items--side-window))
      (should (eq (alist-get 4 (drover-items-test-goes)) 'subagent))
      (setq drover-items--table nil)
      (should (eq (alist-get 4 (drover-items-test-goes)) 'subagent)))))

(ert-deftest drover-items-test-follow-heading ()
  "RET shows the heading of an item, else opens its link, where the user works."
  (drover-items-test-with-view
    (let ((origin (selected-window))
          (opened nil))
      (with-current-buffer (drover-items-test-view)
        (goto-char (oref (drover-items--section 3) start))
        (drover-items-follow))
      (should (eq (selected-window) origin))
      (should (eq (window-buffer origin) (find-buffer-visiting file)))
      (with-current-buffer (window-buffer origin)
        (should (= (point) (window-point origin)))
        (should (looking-at-p "\\*\\* WAITING Hear from the vendor")))
      ;; The side list stays, on its session.
      (should (window-live-p (drover-items--side-window)))
      (drover-items--follow)
      (should (equal (drover-items-test-shown) "· Session s1"))
      ;; Without a heading, its link.
      (cl-letf (((symbol-function 'org-link-open-from-string) (lambda (link &rest _) (push link opened))))
        (with-current-buffer (drover-items-test-view)
          (goto-char (oref (drover-items--section 1) start))
          (drover-items-follow))
        (should (equal opened '("[[https://example.com/cache][the bug]]")))
        (should (eq (selected-window) origin))
        (with-current-buffer (drover-items-test-view)
          (goto-char (oref (drover-items--section 4) start))
          (should (string-match-p "Item 4 has no heading and no link"
                                  (cadr (should-error (drover-items-follow) :type 'user-error)))))))))

(ert-deftest drover-items-test-prompt ()
  "The default prompt stands alone: it names no skill, and tells every step for each place."
  (drover-items-test-with-view
    (let ((text (drover-items-prompt-text nil)))
      (should (string-prefix-p "I chose where these items of the list of this session go:\n\n" text))
      (should-not (string-match-p "skill" text))
      (should-not (string-match-p "%[ik]" text))
      (dolist (told '(;; A subagent, which the agent starts and manages itself.
                      "An item that goes to a subagent:\n\n1. Run the item in a subagent that you start and manage yourself.  Write no Org heading for it.\n2. Brief the subagent so that the brief reads alone.\n3. Answer the questions of the subagent yourself.\n4. Report the result of the subagent in this session.\n5. Update the status of the item with `drover-session-items-set`.\n"
                      ;; A new session or a fork starts from a prompt the agent writes, and gets no heading.
                      "An item that goes to a new session or to a fork:\n"
                      "1. Write the first prompt of its session yourself, so that it reads alone for a reader who saw nothing of this conversation: the goal, what is known with paths and links, the decisions already made, the limits, and when it is done.\n"
                      "2. For a new session, call `drover-session-create` with that prompt, `directory`, and `agent`.\n"
                      "3. For a fork, call `drover-session-fork` with `agent` and a `prompt` that names the item.  A fork starts from this whole conversation, so only that prompt tells the fork which item is its own.  A refused fork ends that item: say so, and start nothing in its place.\n"
                      ;; The agent chooses whether the session plans or builds.
                      "4. Choose `agent` yourself: `build` when the research is done and the prompt says what to build, `plan` when design decisions remain.\n"
                      ;; An item that has a heading keeps it, and starts from it.
                      "5. Write no Org heading.  An item that has a heading keeps it, and starts from it: for a new session, call `drover-task-start` with the ID of the heading, `repo` or `directory`, and `agent`, instead of `drover-session-create`; for a fork, give the ID of the heading as `task`.\n"
                      "6. Do not ask the session to report back.\n"
                      "7. Record the session on its item: call `drover-session-items-set` with the `id`, `title` and `status` of the item, and the `key` or the `link` of the session as `session`.\n"
                      ;; Saved for later, it gets a heading at the place the user chose.
                      "An item saved for later:\n\n1. Write its Org heading with `org-add-todo`, with the place given as its `parent_uri`.  The tool gives the heading its ID.\n2. Write the body of the heading as a brief that reads alone, for a reader who saw nothing of this conversation.  The brief holds the goal, what is known with paths and links, the decisions already made, the limits, and when the item is done.\n3. Start nothing.\n4. Record the heading on its item: call `drover-session-items-set` with the `id`, `title` and `status` of the item, and its `heading`.\n"
                      "Done when each item has its session or its heading, or its subagent ran, and your reply holds the link of each new session, the `link` that the tool returned, and of each heading written, `[[id:ID][title]]`."))
        (ert-info (told :prefix "Told: ")
          (should (string-search told text))))
      ;; No session reports to this one, and none but an item saved gets a heading.
      (should-not (string-search "drover-session-send" text))
      (should-not (string-search "report paragraph" text))
      (should (length= (split-string text "org-add-todo") 2))
      (let ((drover-items-prompt "%i -> (100%%)"))
        (should (equal (drover-items-prompt-text nil) " -> (100%)"))))))

(ert-deftest drover-items-test-apply ()
  "Applying asks a place for the items saved for later alone, and tells the session where each item goes."
  (drover-items-test-with-view
    (drover-items-test-choose 1 'session)
    (drover-items-test-choose 3 'fork)
    (drover-items-test-choose 4 'subagent)
    (drover-items-test-choose 5 'save)
    (let* ((view (drover-items-test-view))
           (origin (drover-list--main-window))
           (windows (window-list)))
      (with-current-buffer view
        (drover-items-apply))
      ;; A place for the item saved for later, which gets a heading: none for the one
      ;; going to a new session, the one whose heading is written, nor the one a subagent takes.
      (should (equal (mapcar #'car (reverse asked)) '("Item 5, Benchmark, its heading goes under")))
      (should (equal (mapcar #'cadr (reverse asked)) '(nil)))
      ;; Targets of the current buffer, an Org one.
      (should (eq (nth 2 (car asked)) (find-buffer-visiting file)))
      ;; The place, a heading, has an ID now, the one thing drover wrote.
      (let ((id (with-current-buffer (find-buffer-visiting file)
                  (goto-char (point-min))
                  (re-search-forward "^\\*\\* Notes")
                  (org-entry-get nil "ID"))))
        (should id)
        (let ((text (drover-handoff-test-take)))
          (should (string-prefix-p "I chose where these items of the list of this session go:\n\n" text))
          ;; A new session gets no heading: nothing is said of one.
          (should (string-search "- Item 1, \"Cache key\" (open): to a new session.\n  Link: [[https://example.com/cache][the bug]]\n  Next step: Measure it\n"
                                 text))
          ;; One that has a heading keeps it, and starts from it.
          (should (string-search "- Item 3, \"Vendor\" (blocked): to a fork of this session.  It has a heading, [[id:H-WAITING][Hear from the vendor]]: start it from that heading.\n" text))
          ;; A subagent takes it: no place, no heading.
          (should (string-search "- Item 4, \"Rename\" (open): to a subagent of this session.\n" text))
          (should (string-search (format "- Item 5, \"Benchmark\" (open): saved for later.  Its heading goes under `org-id://%s` (the heading \"work.org/Projects/Notes\").\n" id)
                                 text))
          (should (string-search "  Note: Later\n  on" text))
          ;; Done, it goes nowhere: the prompt leaves it out.
          (should-not (string-search "Old fix" text))
          ;; No session is told to report back.
          (should-not (string-search "drover-session-send" text))))
      ;; The prompt went in no window of its own; the side list stays.
      (should (equal (window-list) windows))
      (should (window-live-p (drover-items--side-window)))
      (should (eq (window-buffer origin) drover-handoff-test-buffer))
      ;; The items told of are sent.
      (let ((list (drover-items-list-of (drover-find 'fake "s1"))))
        (should (equal (mapcar (lambda (item) (car (plist-get item :sent))) (plist-get list :items))
                       '(session nil fork subagent save))))
      (with-current-buffer view
        (should (eq (get-text-property (+ (oref (drover-items--section 4) start) 2) 'face) 'opencode-setting-inherited)))
      (should (seq-find (lambda (message) (string-match-p "\\`Session s1 is told where 4 items go\\'" message))
                        drover-handoff-test-messages))
      ;; Applied again, nothing is told anew: nothing is sent.
      (setq asked nil)
      (with-current-buffer view
        (drover-items-apply))
      (should-not asked)
      (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 0.5))
      (should (equal (car drover-handoff-test-messages) "No item of Session s1 is to be told of: nothing sent")))))

(ert-deftest drover-items-test-apply-draft-and-turn ()
  "The prompt never goes over a draft, and waits for a running turn to end."
  (drover-items-test-with-view
    (drover-items-test-choose 1 'subagent)
    (setq drover-handoff-test-blocker "the input holds a draft")
    (with-current-buffer (drover-items-test-view)
      (drover-items-apply))
    (should (drover-handoff-test-wait
             (lambda () (eq (plist-get (car (drover-items-test-jobs)) :status) 'waiting))))
    (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 1.2))
    (setq drover-handoff-test-blocker nil)
    (should (string-search "Cache key" (drover-handoff-test-take)))
    (should (drover-handoff-test-wait (lambda () (null (drover-items-test-jobs)))))
    ;; A running turn: once it ended.
    (drover-handoff-test-session :status 'working)
    (drover-items-test-choose 4 'session)
    (with-current-buffer (drover-items-test-view)
      (drover-items-apply))
    (let ((job (car (drover-items-test-jobs))))
      (should (eq (plist-get job :turn) t))
      (should (eq (plist-get job :hidden) t)))
    (should (equal (car drover-handoff-test-messages) "Session s1 is told where 1 item goes, once its turn ends"))
    (should-not (drover-handoff-test-wait (lambda () drover-handoff-test-submitted) 0.5))
    (drover-handoff-test-session :status 'idle)
    (drover-schedule--turn-check)
    (should (string-search "- Item 4, \"Rename\" (open): to a new session." (drover-handoff-test-take)))))

(defun drover-items-test-jobs ()
  "Return the prompts of lists of items the queue holds."
  (seq-filter (lambda (job) (equal (plist-get job :origin) drover-items-origin)) (drover-schedule--jobs)))

;;;; Places of headings

(ert-deftest drover-items-test-places ()
  "A place is read as Org's refile reads one: an ID given, the top of a file, refused files and hosts."
  (drover-items-test-with-org
    (let ((answers nil)
          (offered nil)
          (prompts nil))
      (cl-letf (((symbol-function 'org-refile-get-location)
                 (lambda (prompt &optional _buffer _new)
                   (push prompt prompts)
                   (push (car org-refile-history) offered)
                   (let ((answer (pop answers)))
                     (if (functionp answer) (funcall answer) answer)))))
        ;; A heading with an ID keeps it; the top of a file is named by its path.
        (setq answers (list (list "work.org/Projects/Drover/" file nil
                                  (with-current-buffer (find-buffer-visiting file)
                                    (goto-char (point-min))
                                    (search-forward "** Drover")
                                    (copy-marker (line-beginning-position))))))
        (should (equal (drover-handoff-read-place "Where")
                       (list :uri "org-id://PLACE-DROVER" :name "work.org/Projects/Drover" :file file
                             :id "PLACE-DROVER")))
        ;; A heading chosen is among those offered a host reading no place.
        (should (equal drover-handoff-places '((:id "PLACE-DROVER" :name "work.org/Projects/Drover"))))
        (setq answers (list (list "work.org" file nil nil)))
        (should (equal (plist-get (drover-handoff-read-place "Where") :uri)
                       (concat "org-headline://" (string-replace "#" "%23" file))))
        ;; The place chosen last is offered first.
        (should (equal offered '("work.org/Projects/Drover/" nil)))
        (should (equal drover-handoff-place-history '("work.org" "work.org/Projects/Drover/")))
        ;; The top of a file, which has no ID, is not.
        (should (length= drover-handoff-places 1))
        ;; For another host's agent, a heading alone: asked again, saying why.
        (setq answers (list (list "work.org" file nil nil)
                            (list "work.org/Projects/Drover/" file nil
                                  (with-current-buffer (find-buffer-visiting file)
                                    (goto-char (point-min))
                                    (search-forward "** Drover")
                                    (point))))
              prompts nil)
        (should (equal (plist-get (drover-handoff-read-place "Where" nil t) :id) "PLACE-DROVER"))
        (should (equal (car prompts) "The top of a file has no ID, which another host's agent finds a place by.  Where"))
        ;; A worktree's copy of a file.
        (cl-letf (((symbol-function 'drover-task-org-copy-p) #'identity))
          (setq answers (list (list "work.org" file nil nil)) prompts nil)
          (should-error (progn
                          (cl-letf (((symbol-function 'org-refile-get-location)
                                     (lambda (prompt &rest _)
                                       (push prompt prompts)
                                       (if (cdr prompts) (user-error "Stopped") (list "work.org" file nil nil)))))
                            (drover-handoff-read-place "Where")))
                        :type 'user-error)
          (should (string-search "work.org is a worktree's copy: " (car prompts))))
        ;; A place offered that is gone is dropped, and asked again.
        (setq drover-handoff-place-history '("work.org/Gone/")
              offered nil
              answers (list (lambda () (user-error "Invalid target location"))
                            (list "work.org" file nil nil)))
        (should (drover-handoff-read-place "Where"))
        (should (equal (reverse offered) '("work.org/Gone/" nil)))
        (should (equal drover-handoff-place-history '("work.org")))))))

(ert-deftest drover-items-test-places-kept ()
  "The places chosen are kept in drover's state directory: after a restart the last is offered first."
  (drover-items-test-with-org
    (drover-test-with-state
      (let ((drover-handoff--places-read nil)
            (offered nil))
        (cl-letf (((symbol-function 'org-refile-get-location)
                   (lambda (&rest _)
                     (push (car org-refile-history) offered)
                     (list "work.org/Projects/Drover/" file nil
                           (with-current-buffer (find-buffer-visiting file)
                             (goto-char (point-min))
                             (search-forward "** Drover")
                             (copy-marker (line-beginning-position)))))))
          (drover-handoff-read-place "Where")
          (should (file-exists-p (drover-handoff-places-file)))
          ;; Another Emacs: nothing in memory, the file read as a place is first read.
          (let ((drover-handoff-place-history nil)
                (drover-handoff-places nil)
                (drover-handoff--places-read nil))
            (setq offered nil)
            (drover-handoff-read-place "Where")
            (should (equal offered '("work.org/Projects/Drover/")))
            (should (equal drover-handoff-places '((:id "PLACE-DROVER" :name "work.org/Projects/Drover")))))
          ;; A file that does not read is told of, and taken for none.
          (let ((drover-handoff-place-history nil)
                (drover-handoff-places nil)
                (drover-handoff--places-read nil)
                (warnings nil))
            (with-temp-file (drover-handoff-places-file) (insert "(:version 99"))
            (cl-letf (((symbol-function 'drover-warn)
                       (lambda (format-string &rest arguments) (push (apply #'format format-string arguments) warnings))))
              (drover-handoff--places-load))
            (should-not drover-handoff-place-history)
            (should (string-prefix-p "The places chosen for headings were not read" (car warnings)))))))))

(ert-deftest drover-items-test-place-id-written ()
  "A heading chosen as a place without an ID gets one, its file saved; nothing else changes."
  (drover-items-test-with-org
    (let* ((buffer (find-buffer-visiting file))
           (marker (with-current-buffer buffer
                     (goto-char (point-min))
                     (search-forward "** Notes")
                     (copy-marker (line-beginning-position))))
           (id (drover-task-org-place-id marker)))
      (should (string-match-p drover-items--id-regexp id))
      (should-not (buffer-modified-p buffer))
      (should (string-search (format "** Notes\n:PROPERTIES:\n:ID:       %s\n:END:\n* Items" id)
                             (with-temp-buffer (insert-file-contents file) (buffer-string))))
      ;; Asked again, the same.
      (should (equal (drover-task-org-place-id marker) id)))))

;;;; The menu and Anvil

(ert-deftest drover-items-test-menu ()
  "The menu names the side list, with the open items of the session at point."
  (drover-items-test-with-view
    (let ((session (drover-find 'fake "s1")))
      (should (drover-items-shown-p session))
      (should-not (drover-items-shown-p (drover-test-session "none")))
      (cl-letf (((symbol-function 'drover-dispatch-session) (lambda (&rest _) session)))
        (should (equal (substring-no-properties (drover--dispatch-items-description)) "Items 4")))
      (cl-letf (((symbol-function 'drover-dispatch-session) (lambda (&rest _) (drover-test-session "none"))))
        (should (equal (drover--dispatch-items-description) "Items"))))
    (should (eq (keymap-lookup drover-session-map "*") #'drover-items))))

(ert-deftest drover-items-test-registered ()
  "Both tools are registered with Anvil, under their names and arguments."
  (drover-anvil-test-with (list (drover-test-session "a")) nil
                          (drover-anvil-test-with-anvil
                           (let* ((list (json-parse-string
                                         (anvil-server-process-jsonrpc
                                          (json-serialize '((jsonrpc . "2.0") (id . 1) (method . "tools/list")))
                                          drover-anvil-server-id)
                                         :object-type 'alist :array-type 'list))
                                  (tools (alist-get 'tools (alist-get 'result list))))
                             (pcase-dolist (`(,name ,required . ,arguments)
                                            '(("drover-session-items-set" ("items") "items" "key" "review")
                                              ("drover-session-items" nil "key")))
                               (let* ((tool (seq-find (lambda (tool) (equal (alist-get 'name tool) name)) tools))
                                      (schema (alist-get 'inputSchema tool)))
                                 (should tool)
                                 (should (equal (sort (mapcar (lambda (property) (symbol-name (car property)))
                                                              (alist-get 'properties schema))
                                                      #'string<)
                                                arguments))
                                 (should (equal (alist-get 'required schema) required))))
                             ;; Their descriptions say what they do, and send no item anywhere.
                             (dolist (name '("drover-session-items-set" "drover-session-items"))
                               (let ((description (alist-get 'description
                                                             (seq-find (lambda (tool) (equal (alist-get 'name tool) name))
                                                                       tools))))
                                 (should (string-match-p "the caller's by default" description))
                                 (dolist (word '("propos" "fork" "subagent" "new session" "hand" "prompt" "rather than"
                                                 "should" "must"))
                                   (should-not (string-match-p word description)))))
                             (let ((items-set (seq-find (lambda (tool) (equal (alist-get 'name tool) "drover-session-items-set")) tools)))
                               (should-not (assq 'proposal (alist-get 'properties
                                                                      (alist-get 'items (alist-get 'properties (alist-get 'inputSchema items-set))))))
                               (should (equal (alist-get 'type (alist-get 'items (alist-get 'properties (alist-get 'inputSchema items-set))))
                                              "array"))
                               (should (equal (alist-get 'type (alist-get 'review (alist-get 'properties (alist-get 'inputSchema items-set))))
                                              "boolean"))))
                           ;; Through the dispatcher, the items arrive as JSON makes them.
                           (let ((answer (drover-anvil-test-json
                                          (drover-anvil-test-tool-text
                                           (anvil-server-process-jsonrpc
                                            (drover-anvil-test-call 2 "drover-session-items-set"
                                                                    '((key . "fake/a")
                                                                      (items . [((title . "Through Anvil") (status . "open"))])
                                                                      (review . :json-false)))
                                            drover-anvil-server-id)))))
                             (should (equal (alist-get 'title (car (alist-get 'items answer))) "Through Anvil"))
                             ;; A review, which older text passes, is taken and ignored.
                             (should-not (assq 'review answer)))
                           (should (string-match-p "has a type Org does not know, sftp"
                                                   (drover-anvil-test-tool-text
                                                    (anvil-server-process-jsonrpc
                                                     (drover-anvil-test-call 3 "drover-session-items-set"
                                                                             '((key . "fake/a")
                                                                               (items . [((title . "Made up") (status . "open")
                                                                                          (link . "sftp://x/y"))])))
                                                     drover-anvil-server-id)))))))

;;;; Drafts in the side list

(ert-deftest drover-items-test-side-drafts ()
  "The side list shows the session's drafts above its items, and acts on the one at point."
  (drover-items-test-with-view
    (require 'drover-drafts)
    (let* ((drover-drafts--table nil)
           (drover-drafts-status-icons '((draft . "D") (approved . "A") (sending . "S") (sent . "V") (discarded . "X")))
           (drover-drafts-kind-icons '((slack . "#") (email . "@")))
           (sent nil)
           (drover-drafts-senders `((slack . ,(lambda (draft callback)
                                                (push draft sent)
                                                (funcall callback '(:link "https://x.slack.com/archives/C1/p1"))))))
           (session (drover-find 'fake "s1"))
           (key (drover-drafts--key session))
           (edited nil)
           (inhibit-message t))
      (drover-drafts-create session 'slack '(:channel "C1") "First draft\nwith two lines")
      (drover-drafts-create session 'slack '(:channel "C2") "Second draft")
      (drover-items-test-view)
      (let ((lines (drover-items-test-lines)))
        (should (equal (seq-take lines 4) '("Drafts" "D # #1 First draft with two lines" "D # #2 Second draft" "Items")))
        (should (member "o   1 Cache key" (mapcar #'string-trim-right lines))))
      ;; On a draft: RET edits it, C-c C-a approves it, C-c C-c sends it.
      (goto-char (point-min))
      (drover-items-next 2)
      (should (equal (drover-items--draft-at-point) (cons session 2)))
      (cl-letf (((symbol-function 'drover-drafts-edit) (lambda () (interactive) (setq edited (drover-drafts-at-point)))))
        (call-interactively (key-binding (kbd "RET"))))
      (should (equal edited (cons session 2)))
      (call-interactively (key-binding (kbd "C-c C-a")))
      (should (eq (plist-get (drover-drafts-get key 2) :status) 'approved))
      (should (equal (nth 2 (drover-items-test-lines)) "A # #2 Second draft"))
      (goto-char (point-min))
      (drover-items-next 2)
      (call-interactively (key-binding (kbd "C-c C-c")))
      (should (equal (plist-get (car sent) :text) "Second draft"))
      (should (equal (nth 2 (drover-items-test-lines)) "V # #2 Second draft"))
      ;; Its details show the whole text, where it goes and how it went.
      (goto-char (point-min))
      (drover-items-next 2)
      (magit-section-show (magit-current-section))
      (let ((lines (drover-items-test-lines)))
        ;; Under their labels, the side window being narrow.
        (should (member " Sent" lines))
        (should (seq-find (lambda (line) (string-search "https://x.slack.com/archives/" line)) lines)))
      ;; Off a draft, C-c C-c applies the items' choices, as before.
      (goto-char (point-min))
      (drover-items-next 4)
      (should-not (drover-items--draft-at-point)))))

(ert-deftest drover-items-test-side-draft-files ()
  "The side list counts the files of a draft on its line, names each in its details, and removes one."
  (drover-items-test-with-view
    (require 'drover-drafts)
    (let* ((drover-drafts--table nil)
           (drover-drafts-status-icons '((draft . "D") (approved . "A") (sending . "S") (sent . "V") (discarded . "X")))
           (drover-drafts-kind-icons '((slack . "#") (email . "@")))
           (drover-drafts-file-icon "+")
           (session (drover-find 'fake "s1"))
           (key (drover-drafts--key session))
           (one (expand-file-name "one.txt" drover-state-directory))
           (two (expand-file-name "two.txt" drover-state-directory))
           (inhibit-message t))
      (with-temp-file one (insert "1"))
      (with-temp-file two (insert "22"))
      (drover-drafts-create session 'slack '(:channel "C1") "With files"
                            (drover-drafts-check-files 'slack (list one two)))
      (drover-items-test-view)
      (should (equal (nth 1 (drover-items-test-lines)) "D # #1 +2 With files"))
      (goto-char (point-min))
      (drover-items-next 1)
      (magit-section-show (magit-current-section))
      (should (seq-find (lambda (line) (string-search "+ one.txt (1 B) in" line)) (drover-items-test-lines)))
      ;; C-c C-d on a file's line removes that one.
      (goto-char (point-min))
      (search-forward "two.txt (2 B)")
      (should (equal (drover-items--draft-at-point) (cons session 1)))
      (call-interactively (key-binding (kbd "C-c C-d")))
      (should (equal (mapcar (lambda (file) (plist-get file :path)) (plist-get (drover-drafts-get key 1) :files))
                     (list one)))
      (should (equal (nth 1 (drover-items-test-lines)) "D # #1 +1 With files")))))

(provide 'drover-items-test)
;;; drover-items-test.el ends here
