;;; drover-task-org.el --- The Org headings of tasks: found, read and written  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: outlines, convenience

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

;; A task is an Org heading, found by its ID alone: headings move, and
;; ejira, syncing them with Jira, gives a heading the key of its issue
;; as ID once created, keeping the ID before as ORIG_ID; so a heading
;; is found by either.  What drover writes on a heading is properties
;; whose names begin with DROVER_ and notes in its LOGBOOK, nothing
;; else: never ejira's properties, the title, the TODO keyword but on
;; the user's word, the body, nor a child heading, which ejira would
;; take for an issue or a comment.  The files tasks are in are those Org
;; knows, of the agenda and of the ID locations: no others are looked
;; in, nor is a file in a linked worktree, a copy of a tracked file such
;; as a repository's todo.org, unless Org names it itself.  A command on
;; a heading of another file offers to add it to the agenda (see
;; `drover-task-org-admit').

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'org)
(require 'org-element)
(require 'drover-core)
(require 'drover-task-git)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 20))
  (load "drover-core" nil t))

(declare-function org-id-locations-load "org-id" ())
(declare-function org-id-get-create "org-id" (&optional force))
(declare-function org-id-add-location "org-id" (id file))
(defvar org-id-locations)
(defvar org-id-files)
(defvar ejira-push-on-save)

(defcustom drover-task-decided-states '("CANCELED" "CANCELLED")
  "Done keywords of the headings of items decided rather than done.
An item of a session's list whose heading has one of these is
`decided'; another done keyword is `done' (see
`drover-task-org-status')."
  :type '(repeat string)
  :group 'drover)

(defcustom drover-task-blocked-states '("WAITING" "BLOCKED" "HOLD")
  "Keywords of the headings of items blocked.
An item of a session's list whose heading has one of these, not done
and not scheduled, is `blocked' (see `drover-task-org-status')."
  :type '(repeat string)
  :group 'drover)

(defconst drover-task-org-jira-regexp "\\`[A-Z][A-Z0-9]+-[0-9]+\\'"
  "What a Jira key looks like, as ejira makes it the ID of a heading.")

(defconst drover-task-org-property-regexp "\\`DROVER_[A-Z0-9_]+\\'"
  "What the names of the properties drover writes match.")

(defconst drover-task-org-body-limit 6000
  "Characters of a heading's body a task's prompt quotes at most.")

(defconst drover-task-org-attempts 9
  "Attempts a heading tells at most, the properties of each ending in its number.")

;;;; Finding headings

(defconst drover-task-org--id-regexp "^[ \t]*:\\(ORIG_\\)?ID:[ \t]+\\(.*?\\)[ \t]*$"
  "What a line giving a heading its ID or ORIG_ID matches, as Org reads one.")

(defvar-local drover-task-org--ids nil
  "The lines of this buffer giving IDs, as (TICK . TABLE), or nil.
As they were at TICK, of `buffer-chars-modified-tick': TABLE maps
\(ORIG . ID), ID in lower case and ORIG non-nil for an ORIG_ID, to
their positions, in order.")

(defun drover-task-org--ids ()
  "Return the table of the lines giving IDs in the current buffer.
See the variable `drover-task-org--ids'.  The buffer is read once for
all the IDs looked for in it until it changes: most are looked for in
buffers not holding them."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car drover-task-org--ids) tick)
      (let ((table (make-hash-table :test #'equal))
            (case-fold-search t))
        (org-with-wide-buffer
         (goto-char (point-min))
         (while (re-search-forward drover-task-org--id-regexp nil t)
           (push (match-beginning 0)
                 (gethash (cons (and (match-beginning 1) t) (downcase (match-string-no-properties 2))) table))))
        (maphash (lambda (key positions) (puthash key (nreverse positions) table)) table)
        (setq drover-task-org--ids (cons tick table))))
    (cdr drover-task-org--ids)))

(defun drover-task-org--position (id)
  "Return the position of the heading of ID in the current buffer, or nil.
Its ID, else its ORIG_ID, the ID ejira replaced.  A line giving ID
counts in a property drawer only, as for `org-find-property', which
reads the buffer at each call."
  (let ((table (drover-task-org--ids))
        (id (downcase id)))
    (org-with-wide-buffer
     (seq-some (lambda (orig)
                 (seq-some (lambda (position)
                             (goto-char position)
                             (when (org-at-property-p)
                               (org-back-to-heading-or-point-min t)
                               (point)))
                           (gethash (cons orig id) table)))
               '(nil t)))))

(defun drover-task-org--marker-in (buffer id)
  "Return a marker at the heading of ID in BUFFER, or nil."
  (with-current-buffer buffer
    (when-let* (((derived-mode-p 'org-mode))
                (position (drover-task-org--position id)))
      (copy-marker position))))

(defvar drover-task-org--replaced (make-hash-table :test #'equal)
  "The ID of each heading read that has an ORIG_ID, by that ORIG_ID.
The ID locations name the file of an ID alone, and a session goes on
naming its task by the ID ejira replaced.")

(defun drover-task-org--known-file (id)
  "Return the file `org-id-locations' records for ID, or nil.
For the ORIG_ID of a heading read before, the file of its ID.  It is
never looked for anywhere else, nor in the current buffer."
  (require 'org-id)
  (unless org-id-locations
    (ignore-errors (org-id-locations-load)))
  (when (hash-table-p org-id-locations)
    (or (gethash id org-id-locations)
        (when-let* ((new (gethash id drover-task-org--replaced)))
          (gethash new org-id-locations)))))

(defun drover-task-org--note-ids (id orig-id file)
  "Have a heading of ID and ORIG-ID found in FILE be found there again.
ID goes to the ID locations, as Org adds one it finds; ORIG-ID, which
Org knows nothing of, is remembered here.  Any may be nil."
  (when id
    (when file
      (require 'org-id)
      (org-id-add-location id file))
    (when orig-id
      (puthash orig-id id drover-task-org--replaced))))

(defun drover-task-org-marker (id &optional visited-only)
  "Return a marker at the heading of ID, by its ID or ORIG_ID, or nil.
It is looked for in the file `org-id-locations' records alone (see
`drover-task-org--known-file'), visited if need be unless VISITED-ONLY:
never in another, nor by updating the ID locations, which reads every
file.  `drover-task-org-find' looks further.  The buffer of that file
is found by its name, or by its real one, which Org records as it scans,
with no call to the file system, which a file on a network share makes
slow."
  (when-let* (((stringp id))
              ((not (string-empty-p id)))
              (file (drover-task-org--known-file id))
              (buffer (or (get-file-buffer file)
                          (get-truename-buffer (abbreviate-file-name file))
                          (and (not visited-only) (file-readable-p file)
                               (find-file-noselect file t)))))
    (drover-task-org--marker-in buffer id)))

(defun drover-task-org--agenda-entries ()
  "Return the files and directories `org-agenda-files' names, expanded.
As the function `org-agenda-files' reads them, but without telling a
directory from a file, which takes a call to the file system each."
  (mapcar (lambda (entry) (expand-file-name entry org-directory))
          (if (stringp org-agenda-files)
              (ignore-errors (org-read-agenda-file-list))
            org-agenda-files)))

(defun drover-task-org-files ()
  "Return the Org files and directories headings are searched for in.
The files `org-id-locations' names, and the files and directories
`org-agenda-files' names.  No file is looked at: ripgrep searches the
files of a directory, and leaves out those missing."
  (require 'org-id)
  (seq-uniq (append (mapcar #'expand-file-name (seq-filter #'stringp org-id-files))
                    (drover-task-org--agenda-entries))))

(defun drover-task-org--searched-p (file paths)
  "Return non-nil when FILE is one PATHS names, files and directories.
A file of PATHS, or one in a directory of PATHS that `org-agenda-files'
takes, its name matching `org-agenda-file-regexp'."
  (or (member file paths)
      (and (member (file-name-directory file) (mapcar #'file-name-as-directory paths))
           (string-match-p org-agenda-file-regexp (file-name-nondirectory file)))))

(defun drover-task-org-search-regexp (id)
  "Return the regexp, of ripgrep's syntax, of the property lines naming ID."
  (concat "^[ \t]*:(ORIG_)?ID:[ \t]+"
          (replace-regexp-in-string "[^A-Za-z0-9_-]" (lambda (char) (concat "\\\\" char)) id)
          "[ \t]*$"))

(defun drover-task-org-find (id callback)
  "Find the heading of ID and call CALLBACK with a marker at it, or nil.
At once when `drover-task-org-marker' finds it, else once ripgrep looked
for its ID or ORIG_ID in `drover-task-org-files', from a process: the
first file holding it is visited, and searched.  Of a directory, the
Org files directly in it are searched, as `org-agenda-files' takes
them.  A file of the agenda goes before one the ID locations name, which
may be a copy of it: Org's scan reads every Org buffer too.  What it
found, `drover-task-org-marker' finds from then on."
  (if-let* ((marker (drover-task-org-marker id)))
      (funcall callback marker)
    (let ((paths (drover-task-org-files)))
      (if (or (null paths) (not (executable-find "rg")))
          (funcall callback nil)
        (drover-command-run
         "rg task" (append (list "rg" "--files-with-matches" "--no-messages" "--no-ignore"
                                 "--max-depth" "1" "--glob" "*.org" "--path-separator" "/"
                                 "-e" (drover-task-org-search-regexp id) "--")
                           paths)
         (lambda (result)
           (drover-with-reporting "task heading"
             (funcall callback
                      (seq-some (lambda (file)
                                  (and (drover-task-org--searched-p file paths)
                                       (when-let* ((buffer (or (find-buffer-visiting file)
                                                               (find-file-noselect file t)))
                                                   (marker (drover-task-org--marker-in buffer id)))
                                         (org-with-point-at marker
                                           (drover-task-org--note-ids
                                            (org-entry-get nil "ID") (org-entry-get nil "ORIG_ID")
                                            (buffer-file-name buffer)))
                                         marker)))
                                (let ((files (split-string (or (plist-get result :output) "") "\n" t))
                                      (agenda (drover-task-org--agenda-entries)))
                                  (seq-sort-by (lambda (file) (if (drover-task-org--searched-p file agenda) 0 1))
                                               #'< files)))))))))))

(defconst drover-task-org-wait 10
  "Seconds a command waits at most for ripgrep to find a heading.")

(defun drover-task-org-marker-wait (id)
  "Return a marker at the heading of ID, or nil, looking wherever tasks are.
For a command, as the user waits: as `drover-task-org-find' finds it,
within `drover-task-org-wait' seconds."
  (let ((end (+ (float-time) drover-task-org-wait))
        (marker nil)
        (done nil))
    (drover-task-org-find id (lambda (found) (setq marker found done t)))
    (while (and (not done) (< (float-time) end))
      (accept-process-output nil 0.05))
    marker))

;;;; Files Org knows

(defun drover-task-org--among-p (file entries)
  "Return non-nil when FILE is one of ENTRIES, or in a directory of them.
Its name tells, with no call to the file system.  One under another
name, through a link, is told by its real name and those of the entries
that may be it: the files named alike, and the directories."
  (let* ((file (drover-task-canonical file))
         (entries (mapcar #'drover-task-canonical entries))
         (name (file-name-nondirectory file)))
    (or (drover-task-org--searched-p file entries)
        (drover-task-org--searched-p
         (drover-task-real-name file)
         (mapcar #'drover-task-real-name
                 (seq-filter (lambda (entry)
                               (or (equal (file-name-nondirectory entry) name)
                                   (not (string-match-p org-agenda-file-regexp entry))))
                             entries))))))

(defun drover-task-org-agenda-file-p (file)
  "Return non-nil when FILE is of the agenda, as `org-agenda-files' names it."
  (drover-task-org--among-p file (drover-task-org--agenda-entries)))

(defun drover-task-org-copy-p (file)
  "Return non-nil when FILE is in a linked worktree, and not of the agenda.
A copy, then, of a file another checkout tracks: what is written there
goes with the worktree, and the heading it copies tells nothing of it."
  (and (not (drover-task-org-agenda-file-p file))
       (drover-task-git-linked-p file)))

(defun drover-task-org-admit (marker)
  "Have Org know the file of the heading at MARKER, or signal a `user-error'.
For a command on a heading the user chose; return MARKER.  Tasks are
looked for in the files Org knows alone, so a file neither of the
agenda nor of the ID locations is offered to the agenda, added as
`org-agenda-file-to-front' adds one; declined, the command stops.  A
copy in a linked worktree is refused (see `drover-task-org-copy-p').
The heading's ID goes to the ID locations when they do not find it."
  (let* ((buffer (or (buffer-base-buffer (marker-buffer marker)) (marker-buffer marker)))
         (file (or (buffer-file-name buffer)
                   (user-error "%s visits no file: a task is a heading of a file" (buffer-name buffer)))))
    (cond
     ((drover-task-org-agenda-file-p file))
     ((drover-task-git-linked-p file)
      (user-error "%s is a worktree's copy: use the heading of the file it copies" (abbreviate-file-name file)))
     ((drover-task-org--among-p file (drover-task-org-files)))
     ((not (y-or-n-p (format "%s is not in your agenda, where tasks are looked for.  Add it? "
                             (abbreviate-file-name file))))
      (user-error "%s is not in your agenda: no task of it is worked on" (abbreviate-file-name file)))
     (t
      (with-current-buffer buffer
        (org-agenda-file-to-front))
      (unless (drover-task-org-agenda-file-p file)
        (user-error "%s was not added to the agenda" (abbreviate-file-name file)))))
    (when-let* ((id (org-entry-get marker "ID"))
                ((not (drover-task-org-marker id))))
      (drover-task-org--note-ids id (org-entry-get marker "ORIG_ID") file))
    marker))

;;;; The heading point refers to

;; Point refers to a task's heading from an entry of the agenda, from a
;; link to a heading in any buffer (one a session wrote, or one in
;; another entry), or from within the heading's entry.  What it refers
;; to is told without visiting a file, as the menu tells with it which
;; of its keys apply; a link's heading is found as a command runs.

(defconst drover-task-org-link-lines 2
  "Lines a link at point may run on before and after point, outside Org.
A terminal wraps a long link onto the lines below.")

(defun drover-task-org--one-line (text)
  "Return TEXT, a heading or a link's description, as plain text on one line.
Its links show as their descriptions.  Nil for a blank or nil TEXT."
  (when text
    (let ((line (string-trim (replace-regexp-in-string
                              "[ \t\n\r]+" " " (org-link-display-format (substring-no-properties text))))))
      (unless (string-empty-p line)
        line))))

(defun drover-task-org-heading-title ()
  "Return the title of the heading point is on, as plain text on one line.
Its links show as their descriptions; nil for an empty title."
  (drover-task-org--one-line (org-get-heading t t t t)))

(defun drover-task-org--link-at-point ()
  "Return the Org link point is on, as (LINK . DESCRIPTION), or nil.
LINK is unescaped, such as \"id:ID\" or \"file:FILE::*Title\";
DESCRIPTION is its description, or nil.  In an Org buffer, a link as
Org parses it; elsewhere, one written as Org writes links, in brackets,
in angles or plain, within `drover-task-org-link-lines' of point, as
`org-open-at-point-global' finds it."
  (if (derived-mode-p 'org-mode)
      (let ((context (org-element-context)))
        (when (org-element-type-p context 'link)
          (cons (org-element-property :raw-link context)
                (when-let* ((begin (org-element-contents-begin context))
                            (end (org-element-contents-end context)))
                  (buffer-substring-no-properties begin end)))))
    (when (org-in-regexp org-link-any-re drover-task-org-link-lines)
      (let ((text (match-string-no-properties 0)))
        (cond ((string-match (concat "\\`" org-link-bracket-re "\\'") text)
               (cons (org-link-unescape (match-string 1 text)) (match-string 2 text)))
              ((or (string-match (concat "\\`" org-link-angle-re "\\'") text)
                   (string-match (concat "\\`" org-link-plain-re "\\'") text))
               (cons (concat (match-string 1 text) ":" (match-string 2 text)) nil)))))))

(defun drover-task-org--search-task (file search title)
  "Return the task of the heading SEARCH names in FILE, or nil.
FILE nil names the current buffer.  TITLE is the description of the
link, else the task's title is what SEARCH names."
  (let ((search (string-trim search)))
    (when (length> search 1)
      (list :source 'link :file file :buffer (unless file (current-buffer)) :search search
            :title (or title (if (string-prefix-p "*" search) (string-trim (substring search 1)) search))))))

(defun drover-task-org--link-task (link description)
  "Return the task the Org link LINK names, its description DESCRIPTION, or nil.
As `drover-task-org-at-point' returns it, when LINK names a heading:
by its ID, \"id:ID\"; by a search of a file, \"file:FILE::*TITLE\" or
\"file:FILE::#CUSTOM-ID\", FILE relative to `default-directory'; or, in
an Org buffer, by a search of its own headings, \"*TITLE\" or
\"#CUSTOM-ID\".  Links to anything else name no task."
  (let ((link (string-trim (replace-regexp-in-string "[ \t]*\n[ \t]*" " " link)))
        (title (drover-task-org--one-line description)))
    (cond
     ((string-match "\\`id:\\(.+\\)" link)
      (let ((id (replace-regexp-in-string "[ \t]+" "" (car (split-string (match-string 1 link) "::")))))
        (unless (string-empty-p id)
          (list :source 'link :id id :title (or title (concat "id:" id))))))
     ((string-match "\\`[*#]" link)
      (when (derived-mode-p 'org-mode)
        (drover-task-org--search-task nil link title)))
     ((string-match "\\`\\(file\\(?:\\+[a-z]+\\)?:\\)?\\(.+?\\)::\\([*#].*\\)\\'" link)
      (let ((typed (match-beginning 1))
            (file (match-string 2 link))
            (search (match-string 3 link)))
        ;; Untyped, Org reads a link as a file's only when it looks like a path.
        (when (or typed (string-match-p "\\`\\(?:[/~.]\\|[A-Za-z]:[/\\]\\)" file))
          (drover-task-org--search-task (expand-file-name file) search title)))))))

(defun drover-task-org--agenda-task ()
  "Return the task of the agenda entry on the line point is on, or nil."
  (when-let* ((marker (org-get-at-bol 'org-hd-marker))
              ((markerp marker))
              ((buffer-live-p (marker-buffer marker))))
    (list :source 'agenda :marker marker
          :title (org-with-point-at marker (drover-task-org-heading-title)))))

(defun drover-task-org--heading-task ()
  "Return the task of the heading point is on or under in this Org buffer, or nil.
It is found with the buffer widened, so that an entry narrowed to its
body, or folded, is found too."
  (org-with-wide-buffer
   (unless (org-before-first-heading-p)
     (org-back-to-heading t)
     (list :source 'heading :position (point) :title (drover-task-org-heading-title)))))

(defun drover-task-org-at-point ()
  "Return the Org task point refers to, as a plist, or nil.
In the agenda, the entry of the line point is on, whatever links its
line shows.  Elsewhere, the heading a link at point names (see
`drover-task-org--link-task'), else, in an Org buffer, the heading point
is on or under.  :source tells which, `agenda', `link' or `heading';
:title is the heading's title, or the link's description, as plain
text.  No file is visited, nor buffer searched: a link's heading may
not be found (see `drover-task-org-heading-marker').  None in drover's
prompt, an Org buffer whose links name the tasks prompts are about,
where the task commands act on its session."
  (cond ((bound-and-true-p drover-prompt-mode) nil)
        ((derived-mode-p 'org-agenda-mode) (drover-task-org--agenda-task))
        ((when-let* ((link (drover-task-org--link-at-point)))
           (drover-task-org--link-task (car link) (cdr link))))
        ((derived-mode-p 'org-mode) (drover-task-org--heading-task))))

(defun drover-task-org-here-p ()
  "Return non-nil when the task commands act on an Org task from here.
Anywhere in an Org buffer or the agenda, where, if point refers to no
task, `drover-task-org-heading-marker' tells why; elsewhere, on a link
to a heading (see `drover-task-org-at-point').  Never in drover's
prompt, where they act on its session."
  (and (not (bound-and-true-p drover-prompt-mode))
       (or (derived-mode-p '(org-mode org-agenda-mode))
           (and (drover-task-org-at-point) t))))

(defun drover-task-org--nothing-here ()
  "Return why point refers to no Org task, as a message."
  (cond ((derived-mode-p 'org-agenda-mode) "This agenda line is no entry")
        ((derived-mode-p 'org-mode) "Point is not under an Org heading")
        (t "Point is on no Org heading, agenda entry, nor link to a heading")))

(defun drover-task-org--title-words (title)
  "Return the words of TITLE, upper case, its statistics cookies left out.
As Org compares a heading's title with the title a link searches."
  (mapcar #'upcase (split-string (replace-regexp-in-string
                                  "\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]" " " title))))

(defun drover-task-org--search (search)
  "Return the position of the heading SEARCH names in this buffer, or nil.
\"#ID\" names it by its CUSTOM_ID; \"*TITLE\" by its title, as Org's
links do: their words alike but for case, its TODO keyword, priority,
comment, tags and statistics cookies left out."
  (org-with-wide-buffer
   (if (string-prefix-p "#" search)
       (org-find-property "CUSTOM_ID" (string-trim (substring search 1)))
     (let ((words (drover-task-org--title-words (substring search 1))))
       (goto-char (point-min))
       (catch 'found
         (while (re-search-forward org-outline-regexp-bol nil t)
           (when (equal (drover-task-org--title-words (org-get-heading t t t t)) words)
             (throw 'found (line-beginning-position))))
         nil)))))

(defun drover-task-org--link-marker (task)
  "Return a marker at the heading TASK, a link's, names, or signal a `user-error'.
By its ID, as `drover-task-org-marker-wait' finds it; by a search, in the
current buffer, or in its file, visited if need be."
  (or (if-let* ((id (plist-get task :id)))
          (drover-task-org-marker-wait id)
        (let* ((file (plist-get task :file))
               (buffer (or (plist-get task :buffer)
                           (if (file-readable-p file)
                               (find-file-noselect file t)
                             (user-error "%s is not found" (abbreviate-file-name file))))))
          (with-current-buffer buffer
            (unless (derived-mode-p 'org-mode)
              (user-error "%s is no Org buffer" (buffer-name)))
            (when-let* ((position (drover-task-org--search (plist-get task :search))))
              (copy-marker position)))))
      (user-error "The linked heading %s is not found%s" (plist-get task :title)
                  (if (plist-get task :id) " in the files of your agenda" ""))))

(defun drover-task-org-heading-marker (&optional task)
  "Return a marker at the heading of TASK, or signal a `user-error'.
TASK is what `drover-task-org-at-point' returns, by default for point:
an agenda entry's heading, a heading of this buffer, or the heading a
link names, found as `drover-task-org--link-marker' finds it.  For a
command: its file is one Org knows, or is made so (see
`drover-task-org-admit')."
  (let ((task (or task (drover-task-org-at-point)
                  (user-error "%s" (drover-task-org--nothing-here)))))
    (drover-task-org-admit
     (pcase (plist-get task :source)
       ('heading (copy-marker (plist-get task :position)))
       ('agenda (org-with-point-at (plist-get task :marker)
                  (org-back-to-heading t)
                  (point-marker)))
       (_ (drover-task-org--link-marker task))))))

;;;; Reading headings

(defun drover-task-org-jira-key (id properties)
  "Return the Jira key of the heading of ID with PROPERTIES, or nil.
Its JIRA property, else its ID when ejira made it the key."
  (or (cdr (assoc "JIRA" properties))
      (and (stringp id) (let ((case-fold-search nil)) (string-match-p drover-task-org-jira-regexp id)) id)))

(defun drover-task-org-attempt-suffix (number)
  "Return what the properties of the attempt NUMBER end in: \"\" for the first."
  (if (= number 1) "" (format "_%d" number)))

(defun drover-task-org--attempt (number)
  "Return the attempt NUMBER of the heading at point, from its properties.
Those of the first end in nothing, of the second in _2, and so on."
  (let* ((suffix (drover-task-org-attempt-suffix number))
         (worktree (org-entry-get nil (concat "DROVER_WORKTREE" suffix)))
         (directory (org-entry-get nil (concat "DROVER_DIRECTORY" suffix))))
    (when (or worktree directory)
      (list :number number
            :worktree worktree
            :directory (or directory worktree)
            :branch (org-entry-get nil (concat "DROVER_BRANCH" suffix))
            :host (org-entry-get nil (concat "DROVER_HOST" suffix))
            :base (org-entry-get nil (concat "DROVER_BASE" suffix))
            :repo (org-entry-get nil (concat "DROVER_ATTEMPT_REPO" suffix))
            :pr (org-entry-get nil (concat "DROVER_PR" suffix))))))

(defun drover-task-org--folder-link ()
  "Return the first directory a file link of the entry at point names, or nil."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point)))
          (found nil))
      (while (and (not found) (re-search-forward org-link-bracket-re end t))
        (let ((link (match-string-no-properties 1)))
          (when (string-match "\\`file\\(?:\\+[a-z]+\\)?:\\(.+?\\)\\(?:::.*\\)?\\'" link)
            (let ((file (expand-file-name (match-string 1 link))))
              (when (file-directory-p file)
                (setq found (file-name-as-directory file)))))))
      found)))

(defconst drover-task-org-overrides
  '((:finish . "DROVER_FINISH") (:placement . "DROVER_WORKTREES") (:setup . "DROVER_SETUP")
    (:checks . "DROVER_CHECKS") (:teardown . "DROVER_TEARDOWN") (:target . "DROVER_TARGET"))
  "The properties of a heading overriding how its repository works, by key.
DROVER_FINISH is merge-push, merge, pr or none; DROVER_WORKTREES
sibling or default; DROVER_SETUP, DROVER_CHECKS and DROVER_TEARDOWN
shell commands joined by &&; DROVER_TARGET the branch work lands on.")

(defun drover-task-org--overrides ()
  "Return the overrides of the entry at point, inherited, as a plist of strings."
  (let ((overrides nil))
    (pcase-dolist (`(,key . ,property) (reverse drover-task-org-overrides))
      (when-let* ((value (org-entry-get nil property t))
                  ((not (string-blank-p value))))
        (setq overrides (cons key (cons (substring-no-properties (string-trim value)) overrides)))))
    overrides))

(defun drover-task-org-body ()
  "Return the body of the entry at point, its drawers and sub-headings left out.
Bounded to `drover-task-org-body-limit' characters; nil when empty."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (org-end-of-meta-data t)
      (when (< (point) end)
        (let ((text (string-trim
                     (replace-regexp-in-string
                      "^[ \t]*:\\([A-Za-z_-]+\\):[ \t]*\n\\(?:.*\n\\)*?[ \t]*:END:[ \t]*\n?" ""
                      (buffer-substring-no-properties (point) end)))))
          (unless (string-empty-p text)
            (if (> (length text) drover-task-org-body-limit)
                (concat (substring text 0 drover-task-org-body-limit) "\n…")
              text)))))))

(defun drover-task-org-read (marker)
  "Return what the heading at MARKER tells of its task, as a plist.
:id, its ID, :orig-id, the ID ejira replaced, :title, plain text, its
links shown as their descriptions, :todo, its TODO
keyword, :done, non-nil for a done one, :scheduled, non-nil when it has
an Org SCHEDULED time, :category, its Org category,
the task's project, :jira, its Jira key (see `drover-task-org-jira-key'),
:ejira, non-nil for a heading ejira syncs, :file, :repos, the
repositories DROVER_REPO names, inherited, :kind, DROVER_KIND,
inherited, a symbol, :folder, DROVER_FOLDER, inherited, else a
directory a file link of its entry names, :goal-checks,
DROVER_GOAL_CHECKS, inherited, the checks its goals run, joined by &&,
:overrides, a plist of what the heading says of how its repository
works, overriding what the repository says, its properties inherited
and unparsed (see `drover-task-org-overrides'), :attempts, the
worktrees or directories it works in, each with its :number, and
:tick, what tells it changed."
  (with-current-buffer (marker-buffer marker)
    (org-with-point-at marker
      (let* ((properties (org-entry-properties nil 'standard))
             (id (cdr (assoc "ID" properties)))
             (todo (org-get-todo-state))
             (repos (org-entry-get nil "DROVER_REPO" t))
             (kind (org-entry-get nil "DROVER_KIND" t))
             (goal-checks (org-entry-get nil "DROVER_GOAL_CHECKS" t))
             (type (cdr (assoc "TYPE" properties)))
             (attempts nil))
        (drover-task-org--note-ids id (alist-get "ORIG_ID" properties nil nil #'equal) nil)
        ;; A fan-out may leave gaps, an attempt whose place was never made.
        (cl-loop for n from 1 to drover-task-org-attempts
                 for attempt = (drover-task-org--attempt n)
                 when attempt do (push attempt attempts))
        (list :id id
              :orig-id (cdr (assoc "ORIG_ID" properties))
              ;; Its links as their descriptions, without the buffer's faces nor prefixes.
              :title (org-link-display-format (substring-no-properties (org-get-heading t t t t)))
              :todo todo
              :done (and todo (member todo org-done-keywords) t)
              :scheduled (and (org-entry-get nil "SCHEDULED") t)
              :category (let ((category (org-get-category)))
                          (and (stringp category) (not (string-empty-p category))
                               (substring-no-properties category)))
              :jira (drover-task-org-jira-key id properties)
              :ejira (and (stringp type) (string-prefix-p "ejira-" type))
              :file (buffer-file-name (or (buffer-base-buffer) (current-buffer)))
              :repos (and repos (split-string repos "[ \t,]+" t))
              :kind (and kind (not (string-blank-p kind)) (intern (downcase (string-trim kind))))
              :folder (or (when-let* ((folder (org-entry-get nil "DROVER_FOLDER" t)))
                            (file-name-as-directory (expand-file-name folder)))
                          (drover-task-org--folder-link))
              :overrides (drover-task-org--overrides)
              :goal-checks (and goal-checks (not (string-blank-p goal-checks))
                                (substring-no-properties (string-trim goal-checks)))
              :attempts (nreverse attempts)
              :tick (cons (current-buffer) (buffer-chars-modified-tick)))))))

(defun drover-task-org-status (info)
  "Return the status of an item whose heading INFO tells.
INFO is what `drover-task-org-read' read of it.  The status is
`decided' for a done keyword of `drover-task-decided-states', `done'
for another done one; `scheduled' for a heading not done with an Org
SCHEDULED time; else `blocked' for a keyword of
`drover-task-blocked-states', `open' for any other, or for none.  A
scheduled heading is scheduled, blocked or not."
  (let ((todo (plist-get info :todo)))
    (cond ((plist-get info :done)
           (if (member todo drover-task-decided-states) 'decided 'done))
          ((plist-get info :scheduled) 'scheduled)
          ((member todo drover-task-blocked-states) 'blocked)
          (t 'open))))

(defun drover-task-org-fresh-p (info)
  "Return non-nil when INFO, of `drover-task-org-read', still tells its heading."
  (let ((tick (plist-get info :tick)))
    (and (buffer-live-p (car tick))
         (eql (buffer-chars-modified-tick (car tick)) (cdr tick)))))

;;;; Writing headings

(defun drover-task-org--add-note (text)
  "Add a note TEXT to the LOGBOOK of the heading at point, as Org notes go.
In a drawer whatever `org-log-into-drawer' says: a note after the
metadata would be part of the body, which ejira takes for an issue's
description."
  (let ((org-log-into-drawer (if (stringp org-log-into-drawer) org-log-into-drawer t))
        (lines (split-string (string-trim text) "\n")))
    (save-excursion
      (goto-char (org-log-beginning t))
      (cond ((not (bolp)) (insert "\n"))
            ((looking-at "[ \t]*\\S-") (save-excursion (insert "\n"))))
      (if-let* ((item (org-in-item-p)))
          (indent-line-to (let ((struct (save-excursion (goto-char item) (org-list-struct))))
                            (org-list-get-ind (org-list-get-top-point struct) struct)))
        (org-indent-line))
      (insert (org-list-bullet-string "-")
              (org-replace-escapes (cdr (assq 'note org-log-note-headings))
                                   (list (cons "%t" (format-time-string
                                                     (org-time-stamp-format 'long 'inactive)))))
              " \\\\")
      (let ((indent (org-list-item-body-column (line-beginning-position))))
        (dolist (line lines)
          (insert "\n")
          (unless (string-empty-p line)
            (indent-line-to indent)
            (insert line)))))))

(defun drover-task-org--save (buffer)
  "Save BUFFER, as an external change for ejira: no review pops."
  (with-current-buffer buffer
    (dlet ((ejira-push-on-save nil))
      (save-buffer))))

(defun drover-task-org-write (marker properties &optional note)
  "Write PROPERTIES and NOTE on the heading at MARKER, and save its file.
PROPERTIES is an alist (NAME . VALUE), each NAME beginning with
DROVER_, a nil VALUE deleting it; NOTE, a string, goes to its LOGBOOK.
Nothing else of the heading changes.  The file is saved when it had no
unsaved change before, as a change ejira counts but does not review;
otherwise the buffer keeps both, saved when the user saves it.  Signal
an error for another property.  Return non-nil when saved."
  (let ((buffer (marker-buffer marker)))
    (unless (buffer-live-p buffer)
      (error "The task's heading is gone"))
    (pcase-dolist (`(,name . ,_) properties)
      (unless (and (stringp name) (let ((case-fold-search nil))
                                    (string-match-p drover-task-org-property-regexp name)))
        (error "Drover writes no property %s" name)))
    (let* ((base (or (buffer-base-buffer buffer) buffer))
           (clean (not (buffer-modified-p base))))
      (with-current-buffer buffer
        (org-with-point-at marker
          (pcase-dolist (`(,name . ,value) properties)
            (if value
                (org-entry-put nil name (if (stringp value) value (format "%s" value)))
              (org-entry-delete nil name)))
          (when note
            (drover-task-org--add-note note))))
      (when (and clean (buffer-file-name base))
        (drover-task-org--save base)
        t))))

(defun drover-task-org-place-id (marker)
  "Return the Org ID of the heading at MARKER, given one when it has none.
The heading is a place the user chose for the headings agents write:
its ID is how Anvil's Org tools name it, the one thing drover writes on
a heading but DROVER_ properties and LOGBOOK notes.  The file is saved
when it had no unsaved change before, as `drover-task-org-write'
saves."
  (let ((buffer (marker-buffer marker)))
    (unless (buffer-live-p buffer)
      (error "The heading is gone"))
    (let* ((base (or (buffer-base-buffer buffer) buffer))
           (clean (not (buffer-modified-p base)))
           (id nil))
      (with-current-buffer buffer
        (org-with-point-at marker
          (setq id (or (org-entry-get nil "ID")
                       (progn (require 'org-id)
                              (org-id-get-create))))))
      (when (and clean (buffer-modified-p base) (buffer-file-name base))
        (drover-task-org--save base))
      (substring-no-properties id))))

(defun drover-task-org-mark-done (marker)
  "Set the heading at MARKER to its first done keyword, the normal Org way.
As `org-todo' does, its logging included; the file is saved when it
had no unsaved change, as any save, so that ejira offers the issue's
transition through its own review.  Return the keyword."
  (let* ((buffer (marker-buffer marker))
         (base (or (buffer-base-buffer buffer) buffer))
         (clean (not (buffer-modified-p base)))
         (keyword nil))
    (with-current-buffer buffer
      (org-with-point-at marker
        (setq keyword (if (member "DONE" org-done-keywords) "DONE" (car org-done-keywords)))
        (org-todo keyword)))
    (when (and clean (buffer-file-name base))
      (with-current-buffer base (save-buffer)))
    keyword))

(provide 'drover-task-org)
;;; drover-task-org.el ends here
