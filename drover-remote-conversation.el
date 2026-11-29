;;; drover-remote-conversation.el --- What another host's sessions said, read here  -*- lexical-binding: t; -*-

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

;; An archived session of another host runs no terminal to mirror: its
;; view (`drover-remote-show') shows its whole conversation instead, as
;; its host reads it from what its engine records (drover-conversation.el,
;; capability "conv"): the newest page of entries first, earlier pages
;; as the button above them asks, and what is appended as it comes,
;; followed until the view is killed or shown anew, and again as the
;; host's connection comes back.  Prompts and
;; replies are fontified as OpenCode's buffers show Markdown; thinking,
;; tools and what they answered are dimmed, their output cut to a few
;; lines; patches are diffs.  A session whose engine records nothing
;; drover reads shows its last reply and turn instead, as before.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'diff-mode)
(require 'drover-core)
(require 'drover-ui)
(require 'drover-conversation)
(require 'drover-remote)

(defconst drover-remote-conversation-page 60
  "Entries a page of a conversation of another host holds.")

(defconst drover-remote-conversation-output-lines 6
  "Lines of what a tool answered shown at most; its whole text in its tooltip.")

(defvar-local drover-remote-conversation--view nil
  "What the current view of another host's conversation shows, or nil.
A plist: :peer, the peer's name; :key, the session's key there; :from,
the offset of the first line shown, and :more, non-nil when lines
precede it; :to, where the lines shown end; :g, the file's generation;
:stream, the identifier of the stream following it, or nil; :top and
:end, markers before the first entry and after the last; :last, the
kind of the last entry inserted.")

;;;; Entries as text

(defun drover-remote-conversation--time (entry)
  "Return the time of ENTRY as a few dimmed characters, or an empty string."
  (let ((time (plist-get entry :t)))
    (if (numberp time)
        (drover-face (format-time-string "  %Y-%m-%d %H:%M" time) 'drover-dim)
      "")))

(defun drover-remote-conversation--indent (text &optional face)
  "Return TEXT, lines, each indented by four spaces, in FACE if given."
  (mapconcat (lambda (line) (concat "    " (if face (drover-face line face) line) "\n"))
             (split-string (string-trim-right text "\n") "\n")
             ""))

(defun drover-remote-conversation--hunks (hunks)
  "Return HUNKS, lines of a unified diff, indented, in the faces of diffs."
  (mapconcat (lambda (line)
               (concat "    "
                       (drover-face line (cond ((string-prefix-p "@@" line) 'diff-hunk-header)
                                               ((string-prefix-p "+" line) 'diff-added)
                                               ((string-prefix-p "-" line) 'diff-removed)
                                               (t 'diff-context)))
                       "\n"))
             (split-string (string-trim-right hunks "\n") "\n")
             ""))

(defun drover-remote-conversation-entry-text (entry last)
  "Return ENTRY of a conversation as the view shows it, a string.
LAST is the kind of the entry shown before it, a string, or nil: a
reply following anything but a reply gets a heading, as a prompt
always does."
  (let ((kind (plist-get entry :y))
        (text (or (plist-get entry :x) "")))
    (pcase kind
      ("user"
       (concat "\n" (drover-face "You" 'drover-heading) (drover-remote-conversation--time entry) "\n"
               (drover-remote--markdown text) "\n"))
      ("text"
       (concat (if (equal last "text")
                   "\n"
                 (concat "\n" (drover-face "Agent" 'drover-heading) (drover-remote-conversation--time entry) "\n"))
               (drover-remote--markdown text) "\n"))
      ("think" (drover-remote-conversation--indent text 'drover-dim))
      ("tool"
       (concat "  " (drover-face (concat "▸ " (plist-get entry :n)) 'drover-heading)
               (if (string-empty-p (plist-get entry :s)) "" (concat "  " (plist-get entry :s)))
               "\n"))
      ("res"
       (let* ((lines (split-string (string-trim-right text "\n") "\n"))
              (shown (string-join (seq-take lines drover-remote-conversation-output-lines) "\n"))
              (more (- (length lines) drover-remote-conversation-output-lines)))
         (propertize (concat (drover-remote-conversation--indent shown (if (eq (plist-get entry :er) t)
                                                                           'error
                                                                         'drover-dim))
                             (if (> more 0)
                                 (drover-face (format "    … %d more line%s\n" more (if (= more 1) "" "s"))
                                              'drover-dim)
                               ""))
                     'help-echo text)))
      ("patch"
       (concat "  " (drover-face (concat "± " (plist-get entry :f)) 'drover-heading)
               (if (plist-get entry :fr) (concat " ← " (plist-get entry :fr)) "")
               (drover-face (format "  +%d" (plist-get entry :a)) 'success)
               (drover-face (format " −%d" (plist-get entry :d)) 'error)
               "\n"
               (drover-remote-conversation--hunks (plist-get entry :h))))
      ("err" (concat "\n" (drover-face text 'error) "\n"))
      (_ (concat "\n" (drover-face (concat "— " text " —") 'drover-dim) "\n")))))

(defun drover-remote-conversation--entries-text (entries last)
  "Return ENTRIES as text, the first following an entry of kind LAST.
A cons (TEXT . KIND), KIND that of the last of ENTRIES, else LAST."
  (let ((pieces nil))
    (dolist (entry entries)
      (push (drover-remote-conversation-entry-text entry last) pieces)
      (setq last (plist-get entry :y)))
    (cons (apply #'concat (nreverse pieces)) last)))

(defun drover-remote-conversation--decode (entries)
  "Return ENTRIES, a vector a peer sent, as entries checked and bounded."
  (and (vectorp entries)
       (seq-keep #'drover-conversation-checked-entry
                 (append (seq-take entries drover-conversation-page-limit) nil))))

;;;; The view

(defun drover-remote-conversation--set (&rest pairs)
  "Set PAIRS, keys and values, in the current view's plist."
  (let ((view (copy-sequence drover-remote-conversation--view)))
    (while pairs
      (setq view (plist-put view (pop pairs) (pop pairs))))
    (setq drover-remote-conversation--view view)))

(defun drover-remote-conversation--peer (view)
  "Return the peer VIEW shows a conversation of, or nil."
  (drover-remote--peer (plist-get view :peer)))

(defun drover-remote-conversation--earlier-button ()
  "Return the line offering the entries before those shown, a button."
  (concat (propertize "[Earlier entries]" 'face 'link 'mouse-face 'highlight
                      'keymap (let ((map (make-sparse-keymap)))
                                (keymap-set map "RET" #'drover-remote-conversation-earlier)
                                (keymap-set map "<mouse-1>" #'drover-remote-conversation-earlier)
                                map)
                      'help-echo "RET: show the entries before")
          "\n"))

(defun drover-remote-conversation-insert (peer session fallback)
  "Insert at point the conversation of SESSION, of PEER, read there.
In the current buffer, a view of SESSION (see `drover-remote-show'):
its newest page shows once PEER answers, then what is appended as it
comes.  FALLBACK, a function of no argument, is called with point
where the conversation would go when PEER reads none of it, its engine
recording nothing drover reads."
  (drover-remote-conversation-stop)
  (let* ((buffer (current-buffer))
         (top (point-marker))
         (end (progn (insert (drover-face "Reading the conversation…" 'drover-dim) "\n")
                     (point-marker)))
         (key (drover-remote--wire-key session)))
    (set-marker-insertion-type end t)
    (setq drover-remote-conversation--view
          (list :peer (drover-remote--peer-name peer) :key key :top top :end end))
    (add-hook 'kill-buffer-hook #'drover-remote-conversation-stop nil t)
    (drover-remote--request
     peer (list :op "cv" :key key :n drover-remote-conversation-page)
     (lambda (reply error)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (when (eq (plist-get drover-remote-conversation--view :top) top)
             (let ((inhibit-read-only t))
               (save-excursion
                 (delete-region top end)
                 (goto-char top)
                 (cond
                  ((and error (string-prefix-p "none:" error))
                   (setq drover-remote-conversation--view nil)
                   (funcall fallback))
                  (error
                   (insert (drover-face (format "The conversation did not come: %s" error) 'error) "\n"))
                  (t (drover-remote-conversation--show-page reply)))
                 (set-buffer-modified-p nil))))))))))

(defun drover-remote-conversation--show-page (page)
  "Show PAGE, the newest of the conversation, at the top of the current view.
Then follow what is appended to it."
  (let* ((top (plist-get drover-remote-conversation--view :top))
         (end (plist-get drover-remote-conversation--view :end))
         (entries (drover-remote-conversation--decode (plist-get page :e)))
         (shown (drover-remote-conversation--entries-text entries nil)))
    (goto-char top)
    (when (eq (plist-get page :more) t)
      (insert (drover-remote-conversation--earlier-button)))
    (let ((first (point)))
      (insert (if entries (car shown) (drover-face "Nothing said yet.\n" 'drover-dim)))
      (set-marker top first))
    (set-marker end (point))
    (drover-remote-conversation--set :from (and (natnump (plist-get page :from)) (plist-get page :from))
                                     :more (eq (plist-get page :more) t)
                                     :to (and (natnump (plist-get page :to)) (plist-get page :to))
                                     :g (and (stringp (plist-get page :g)) (plist-get page :g))
                                     :last (cdr shown))
    (drover-remote-conversation--follow)))

(defun drover-remote-conversation--follow ()
  "Follow what is appended to the conversation of the current view, if it may."
  (let* ((view drover-remote-conversation--view)
         (peer (drover-remote-conversation--peer view))
         (buffer (current-buffer)))
    (when (and peer (plist-get view :to) (plist-get view :g))
      (let ((id (drover-remote--action-id peer)))
        (drover-remote-conversation--set :stream id)
        (drover-remote--request
         peer (list :op "cvs" :id id :key (plist-get view :key) :from (plist-get view :to) :g (plist-get view :g))
         (lambda (_reply error)
           (when (and error (buffer-live-p buffer))
             (with-current-buffer buffer
               (when (equal (plist-get drover-remote-conversation--view :stream) id)
                 (drover-remote-conversation--set :stream nil)))))
         nil t)))))

(defun drover-remote-conversation-stop ()
  "Stop following the conversation the current view shows, telling its host.
The view shows it no more: what its host still sends goes nowhere."
  (when-let* ((view drover-remote-conversation--view))
    (setq drover-remote-conversation--view nil)
    (when-let* ((id (plist-get view :stream))
                (peer (drover-remote-conversation--peer view))
                (connection (drover-remote--peer-connection peer)))
      (drover-remote--send connection (list :t "cvc" :id id)))))

(defun drover-remote-conversation--views (peer id)
  "Return the live views following the conversation stream ID of PEER."
  (seq-filter (lambda (buffer)
                (let ((view (buffer-local-value 'drover-remote-conversation--view buffer)))
                  (and view (equal (plist-get view :stream) id)
                       (equal (plist-get view :peer) (drover-remote--peer-name peer)))))
              (buffer-list)))

(defun drover-remote-conversation--message (peer message)
  "Take MESSAGE, a `cvd' or `cve' PEER sent, in the view following its stream.
Entries appended go at the end; a file replaced or shrunk has the view
read its newest page anew; a stream stopped is followed no more."
  (let ((id (plist-get message :id)))
    (dolist (buffer (and (stringp id) (drover-remote-conversation--views peer id)))
      (with-current-buffer buffer
        (let ((view drover-remote-conversation--view)
              (inhibit-read-only t))
          (pcase (plist-get message :t)
            ("cvd"
             (let ((shown (drover-remote-conversation--entries-text
                           (drover-remote-conversation--decode (plist-get message :e))
                           (plist-get view :last)))
                   (to (plist-get message :to)))
               (save-excursion
                 (goto-char (plist-get view :end))
                 (insert (car shown)))
               (set-buffer-modified-p nil)
               (drover-remote-conversation--set :last (cdr shown) :to (if (natnump to) to (plist-get view :to)))))
            ("cve"
             (drover-remote-conversation--set :stream nil)
             (when (eq (plist-get message :reset) t)
               (when-let* ((session (drover-remote--shown-session)))
                 (drover-remote-show session t))))))))))

(defun drover-remote-conversation-earlier ()
  "Show the entries of the conversation before those the current view shows."
  (interactive)
  (let* ((view (or drover-remote-conversation--view (user-error "No conversation here")))
         (peer (or (drover-remote-conversation--peer view) (user-error "Its host is not a peer")))
         (buffer (current-buffer))
         (top (plist-get view :top)))
    (unless (plist-get view :more)
      (user-error "Nothing was said before"))
    (pcase-let ((`(,reply ,error)
                 (drover-remote--wait peer (list :op "cv" :key (plist-get view :key) :before (plist-get view :from)
                                                 :n drover-remote-conversation-page)
                                      drover-remote-request-timeout)))
      (when error
        (user-error "The entries before did not come: %s" error))
      (with-current-buffer buffer
        (let* ((entries (drover-remote-conversation--decode (plist-get reply :e)))
               (shown (car (drover-remote-conversation--entries-text entries nil)))
               (inhibit-read-only t))
          (save-excursion
            ;; The button goes; the page goes before what was shown.
            (goto-char top)
            (delete-region (line-beginning-position 0) top)
            (when (eq (plist-get reply :more) t)
              (insert (drover-remote-conversation--earlier-button)))
            (let ((first (point)))
              (insert shown)
              (set-marker top first)))
          (set-buffer-modified-p nil)
          (drover-remote-conversation--set :from (and (natnump (plist-get reply :from)) (plist-get reply :from))
                                           :more (eq (plist-get reply :more) t)))))))

(defun drover-remote-conversation--state (peer state)
  "Follow again the conversations of PEER the views show, once its STATE is open.
The streams they followed ended with the connection: each follows on
from where its lines end, those appended meanwhile coming first.  For
`drover-remote-state-functions'."
  (when (eq state 'open)
    (dolist (buffer (buffer-list))
      (let ((view (buffer-local-value 'drover-remote-conversation--view buffer)))
        (when (and view (equal (plist-get view :peer) (drover-remote--peer-name peer)))
          (with-current-buffer buffer
            (drover-remote-conversation--set :stream nil)
            (drover-remote-conversation--follow)))))))

(add-hook 'drover-remote-conversation-functions #'drover-remote-conversation--message)
(add-hook 'drover-remote-state-functions #'drover-remote-conversation--state)

(defun drover-remote-conversation-unload-function ()
  "Stop following conversations, before drover-remote-conversation is unloaded."
  (remove-hook 'drover-remote-conversation-functions #'drover-remote-conversation--message)
  (remove-hook 'drover-remote-state-functions #'drover-remote-conversation--state)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (drover-remote-conversation-stop)))
  nil)

(provide 'drover-remote-conversation)
;;; drover-remote-conversation.el ends here
