;;; drover-claude-code-ide.el --- Claude Code terminals in drover  -*- lexical-binding: t; -*-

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

;; The `claude-code-ide' backend: the Claude Code sessions of
;; claude-code-ide.el, terminals running the CLI, and the terminals it
;; no longer tracks whose buffer names say they are Claude's (see
;; `drover-claude-code-ide-buffer-regexp').  Sessions run the
;; `claude-code' engine; a session's drover identifier is a token of its
;; buffer, and its engine identifier the conversation the CLI records
;; for the terminal's process.
;;
;; A session's title is its conversation's, as its transcript records it
;; and Claude Code's desktop app shows it (see :recorded-title in
;; `drover-register-backend'), else its terminal's buffer name; the
;; terminal is named after that title as it changes (see
;; `drover-name-buffers-after-titles'), rather than after the
;; terminal's title, which Claude Code sets to the name of the agent it
;; gives a session as its plan is approved.  Renaming a session types
;; /rename in its terminal, so that Claude Code records the title.
;;
;; Statuses come from Ghostel's program status, which Claude Code
;; reports through OSC 7501 (or OSC 9;4): a `blocked' record anywhere
;; waits for the user, then an `error' one fails, else the root record
;; tells whether the session works, is done or idles.  The CLI's live
;; process record also tells work, including a shell still running
;; after a reply ended, and requests; it is followed even while hidden.
;; A turn that ended while the terminal was in front of the user, or looked
;; at since, is seen and idles.  vterm and eat terminals use the process
;; record alone when it is available.  Work the CLI does of its own,
;; compacting a conversation that sat idle before its prompt cache
;; expires, reports work and its end as a turn does, but is none: once
;; the conversation's transcript tells so, the terminal stands as it did
;; before, as old, its turn seen or not as it was (see
;; `drover-claude-code-ide--settle').  The CLI also works on once its
;; turn ended while work it began in the background runs, a subagent or a
;; shell, whose report it goes on with in a turn of its own: once the
;; transcript tells the turn ended, the session is done, then idle, as
;; any turn, its record telling the work left running (see
;; `drover-claude-code-ide--left-running').
;;
;; The prompt starts sessions with the flags its options stand for,
;; switches a running session's permission mode with Shift+Tab, reading
;; the mode its footer shows, its model in the picker /model shows, and
;; its effort on the slider /effort shows, both for this session only, and
;; pastes prompts once the interface reads input.  The backend also tells the
;; `claude-code' engine the start flags and directory claude-code-ide
;; uses (`drover-claude-code-start-flags-function',
;; `drover-claude-code-project-directory-function'), and learns the
;; conversation of every terminal claude-code-ide starts.  The recap of
;; a session's last turn (:recap) is read from the end of its transcript.
;; While a session runs, the models of the catalog its CLI caches are
;; the `claude-code' engine's, a live source `drover-model' remembers.
;;
;; RET in a terminal read rather than typed in, in Ghostel's copy or
;; Emacs mode or vterm's copy mode, quotes the line at point, or the
;; region, in drover's prompt (`drover-claude-code-ide-quote'), as RET
;; does in an OpenCode session's transcript.
;;
;; A session is forked into a new terminal resuming it with
;; --fork-session, compacted by typing /compact, and deleted by closing
;; its terminal, then deleting the files Claude Code keeps of it (see
;; `drover-claude-code-session-files').  claude-code-ide has no archive:
;; drover archives terminals' sessions itself, closing their terminals
;; once no turn runs (:close, :runs-in-buffer), and keeps them listed,
;; while archived, once their terminal is gone, which forking, deleting
;; and recapping need not.
;;
;; A conversation whose terminal closed stays listed, idle, by the
;; `claude-code' backend, which lists Claude Code's transcripts and is
;; installed with this one (see `drover-claude-code-transcripts');
;; opening it resumes it here (`drover-claude-code-ide-resume'), in the
;; directory it ran in.
;;
;; `drover' loads this file once claude-code-ide.el is loaded.

;;; Code:

(require 'drover-core)
(require 'drover-pending)
(require 'drover-model)
(require 'drover-claude-code)
(require 'drover-claude-code-transcripts)
(require 'project)
(require 'seq)
(require 'subr-x)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 49))
  (load "drover-core" nil t))

;; Drover does not require claude-code-ide, so this file compiles
;; without it: what it uses of claude-code-ide is declared here, and
;; claude-code-ide is loaded only when the backend activates
;; (`drover-claude-code-ide--activate').  The accessors of its session
;; structure are declared by file only, as `check-declare' finds no
;; `cl-defstruct' accessor.
(defvar claude-code-ide-cli-extra-flags)
(declare-function claude-code-ide--get-working-directory "ext:claude-code-ide" ())
(declare-function claude-code-ide--start-session "ext:claude-code-ide" (&optional continue resume))
(declare-function claude-code-ide--touch-session "ext:claude-code-ide" (session))
(declare-function claude-code-ide-reflow-set-width "ext:claude-code-ide-reflow" (cols))
(declare-function claude-code-ide-mcp--active-sessions "ext:claude-code-ide-mcp" ())
(declare-function claude-code-ide-mcp--mru-session "ext:claude-code-ide-mcp" (project-dir))
(declare-function claude-code-ide-mcp-session-buffer "ext:claude-code-ide-mcp" (session) t)
(declare-function claude-code-ide-mcp-session-process "ext:claude-code-ide-mcp" (session) t)
(declare-function claude-code-ide-mcp-session-project-dir "ext:claude-code-ide-mcp" (session) t)

;; Terminals are optional: none of them is required.
(defvar ghostel-program-status)
(defvar ghostel-buffer-name-function)
(defvar ghostel--pid)
(defvar ghostel--pending-redraw)
(defvar vterm-buffer-name-string)
(defvar vterm-copy-mode)
(defvar ghostel--input-mode)
(defvar eat-terminal)
(declare-function ghostel-paste-string "ext:ghostel" (string))
(declare-function ghostel-send-string "ext:ghostel" (string))
(declare-function ghostel-send-key "ext:ghostel" (key-name &optional mods))
(declare-function vterm-send-string "ext:vterm" (string &optional paste-p))
(declare-function vterm-send-return "ext:vterm" ())
(declare-function vterm-send-escape "ext:vterm" ())
(declare-function vterm-send-key "ext:vterm" (key &optional shift meta ctrl accept-proc-output))
(declare-function vterm-copy-mode "ext:vterm" (&optional arg))
(declare-function eat-term-send-string "ext:eat" (terminal string))
(declare-function ghostel-cursor-point "ext:ghostel" ())
(declare-function ghostel--commit-frame "ext:ghostel" (buffer))
(declare-function ghostel--uri-at-pos "ext:ghostel-links" (pos))
(declare-function drover-prompt-add-context "drover-prompt" (&optional text))
(declare-function vterm--get-cursor-point "ext:vterm" ())

;;;; Options

(defvar-local drover-claude-code-ide-session-id nil
  "Identifier of the Claude Code session this terminal started, or nil.
Set when drover starts the session with an explicit --session-id, or
when the session's transcript is found after it started.")

(defcustom drover-claude-code-ide-terminal-modes '(ghostel-mode vterm-mode eat-mode)
  "Major modes of the terminals Claude Code sessions run in."
  :type '(repeat symbol)
  :group 'drover)

(defcustom drover-claude-code-ide-buffer-regexp "\\`\\*claude\\*"
  "Regexp matching the names of the terminal buffers of Claude Code sessions.
A live terminal claude-code-ide.el does not track is a session when its
name matches.  A session's title is its buffer name without the match."
  :type 'regexp
  :group 'drover)

(defcustom drover-claude-code-ide-rename-format "*claude* %s"
  "Format of the buffer name drover gives a terminal; %s stands for its title.
The title is its conversation's (see
`drover-name-buffers-after-titles').  A name of this format should
match `drover-claude-code-ide-buffer-regexp', so that the terminal is
known as Claude's once claude-code-ide no longer tracks it."
  :type 'string
  :group 'drover)

;; Buffers are named after titles by drover, for every front end.
(drover--adopt-option 'drover-claude-code-ide-name-after-title 'drover-name-buffers-after-titles)
(define-obsolete-variable-alias 'drover-claude-code-ide-name-after-title
  'drover-name-buffers-after-titles "0.2.0")
(drover--adopt-option 'drover-claude-code-ide-name-limit 'drover-buffer-name-limit)
(define-obsolete-variable-alias 'drover-claude-code-ide-name-limit 'drover-buffer-name-limit "0.2.0")

(defvar drover-claude-code-ide-input-regexp
  ;; The no-break space is spelled by code point: a literal one would not
  ;; survive `whitespace-cleanup'.
  (concat "^\\(?:❯" (string #xa0) "?\\|>" (string #xa0) "\\)")
  "Regexp matching the input caret of Claude Code's interface at a line start.
The CLI draws \">\" or \"❯\", as the terminal has it, and a no-break
space, which older ones left out after \"❯\"; requiring it after \">\"
keeps Markdown quotes of the transcript from matching.")

(defconst drover-claude-code-ide--ready-timeout 30
  "Seconds a prompt waits for a terminal to read input before it is given up.")

(defconst drover-claude-code-ide--ready-interval 0.25
  "Seconds between two looks at a terminal not reading input yet.")

(defconst drover-claude-code-ide--submit-delay 0.1
  "Seconds between pasting a prompt and submitting it.
The interface takes a return arriving with the paste as part of it.")

(defconst drover-claude-code-ide--mode-indicators
  '(("plan mode" . "plan") ("accept edits" . "acceptEdits") ("auto mode" . "auto")
    ("bypass permissions" . "bypassPermissions") ("don't ask" . "dontAsk")
    ("manual mode" . "default"))
  "Claude Code's permission modes, by the words its footer shows for them.
The footer shows \"⏸ plan mode on\", or \"⏵⏵\" and the words of another
mode, below the input box; in the default mode nothing, or \"⏸ manual
mode on\".  Modes are named as --permission-mode takes them.")

(defconst drover-claude-code-ide--mode-regexp
  (concat "\\(?:\\`\\|[^[:alnum:]]\\)\\("
          (regexp-opt (mapcar #'car drover-claude-code-ide--mode-indicators))
          "\\) on\\(?:[^[:alnum:]]\\|\\'\\)")
  "Regexp matching the permission mode Claude Code's footer shows.
Group 1 is the words of the mode.")

(defconst drover-claude-code-ide--footer-lines 4
  "Lines below its input box in which Claude Code shows its permission mode.")

(defconst drover-claude-code-ide--mode-interval 0.1
  "Seconds between two looks at the footer after Shift+Tab was pressed.")

(defconst drover-claude-code-ide--mode-timeout 1.5
  "Seconds the footer is given to show another permission mode after Shift+Tab.")

(defconst drover-claude-code-ide--dialog-lines 40
  "Lines at the end of a terminal in which what a command shows is looked for.")

(defconst drover-claude-code-ide--dialog-interval 0.1
  "Seconds between two looks at what a command shows.")

(defconst drover-claude-code-ide--dialog-timeout 10
  "Seconds Claude Code is given to show what a key pressed in a dialog leads to.
One just started, or on a busy host, took over 3 to show its slider.")

(defconst drover-claude-code-ide--dialog-close-time 1
  "Seconds a dialog given up is looked at after Escape, for one under it.
Escape leads from the question about a model back to the model picker.")

(defconst drover-claude-code-ide--picker-lines 120
  "Lines of the model picker, at most, above the line of its keys.
A narrow terminal gives each model up to four.")

(defconst drover-claude-code-ide--picker-row-regexp
  ;; What a model is for, wrapped in a narrow terminal, stands further right.
  (concat "^ \\{0,3\\}\\([❯>]\\)?[ " (string #xa0) "]\\{0,3\\}"
          "\\(?:\\([0-9]+\\)\\.[ \t]+\\([^ \t\n]+\\(?: [^ \t\n]+\\)*\\)"
          "\\|[^[:alnum:][:space:]]+[ \t]+More models[ \t]*$\\)")
  "Regexp matching a row of the model picker.
Group 1 is the mark of the row chosen, group 2 the number of a model and
group 3 its name, and what marks the model the session runs; a row
without number folds more models.")

(defconst drover-claude-code-ide--picker-key-regexp
  (concat "\\(?:^\\|[ \t]\\)\\(?:\\([[:graph:]]\\)[ \t\n]+to[ \t\n]+use[ \t\n]+this[ \t\n]+session[ \t\n]+only"
          "\\|enter[ \t\n]+to[ \t\n]+expand\\)")
  "Regexp matching what the model picker's keys do to the row chosen.
Group 1 is the key switching this session alone, \"s\" unless bound
otherwise, as \"enter\" saves the model as the default of new sessions;
without group 1, \"enter\" unfolds more models.")

(defconst drover-claude-code-ide--effort-key-regexp
  "\\_<\\(s\\|enter\\)[ \t\n]+to[ \t\n]+use[ \t\n]+this[ \t\n]+session[ \t\n]+only"
  "Regexp matching the key the effort slider sets an effort of one session with.
Group 1 is the key: \"s\", as \"enter\" saves the effort as the
default of new sessions, but \"enter\" for max, which Claude Code never
saves.")

(defconst drover-claude-code-ide--effort-compact-regexp
  "^[ \t]*\\(?:‹ \\([a-z]+\\)\\(?: ›\\)?\\|\\([a-z]+\\) ›\\)[ \t]*$"
  "Regexp matching the effort slider of a terminal too narrow for its track.
It shows the effort chosen alone, group 1 or 2, an arrow on each side
another is.")

(defconst drover-claude-code-ide--effort-asks-regexp
  "^[ \t]*Change effort level\\?[ \t]*$"
  "Regexp matching what Claude Code asks before an effort costs the prompt cache.
It asks when the model keeps no cache across efforts.")

(defconst drover-claude-code-ide--yes-regexp
  ;; The mark is ">" or "❯", as the terminal has it.
  (concat "^[ \t]*[❯>][ " (string #xa0) "]*1\\.[ \t]+Yes,[ \t\n]+switch[ \t\n]+to[ \t\n]+")
  "Regexp matching the answer yes of a question about the cache, while selected.
What it switches to follows.")

(defconst drover-claude-code-ide--rename-delay 1
  "Seconds after /rename at which the conversation's transcript is looked at.
The CLI records the title by then, which drover lists at once rather
than at its next look at the transcripts.")

(defconst drover-claude-code-ide--capture-interval 2
  "Seconds between two looks for the conversation of a new terminal.")

(defconst drover-claude-code-ide--capture-timeout 600
  "Seconds drover looks for the conversation of a new terminal.")


(defconst drover-claude-code-ide--preview-lines 40
  "Lines of a terminal a preview shows.")

(defconst drover-claude-code-ide--draft-lines 200
  "Lines of a terminal drover looks at, at most, for the input box of its cursor.")

(defconst drover-claude-code-ide--draft-limit 20000
  "Characters at most of the draft drover keeps of a terminal it closes.")

(defconst drover-claude-code-ide--session-flags-regexp
  "\\(?:\\`\\|[ \t]\\)\\(?:--resume\\|--continue\\|--session-id\\|-[rc]\\)\\(?:[= \t]\\|\\'\\)"
  "Regexp matching start flags that resume, continue or name a session.")

(defconst drover-claude-code-ide--session-id-flag-regexp
  "\\(?:\\`\\|[ \t]\\)--session-id[= \t]+['\"]?\\([[:xdigit:]]\\{8\\}\\(?:-[[:xdigit:]]\\{4\\}\\)\\{3\\}-[[:xdigit:]]\\{12\\}\\)"
  "Regexp matching a --session-id flag; group 1 is its identifier.")

;;;; Terminal buffers

(defvar drover-claude-code-ide--counter 0
  "Count of the tokens given to terminals.")

(defvar-local drover-claude-code-ide--token nil
  "Identifier of this terminal's session in drover, given when first listed.")
;; A token names a session for as long as its buffer lives.
(put 'drover-claude-code-ide--token 'permanent-local t)

(defvar-local drover-claude-code-ide--created nil
  "Time, as a float, at which claude-code-ide created this terminal, or nil.")

(defvar-local drover-claude-code-ide--project nil
  "The project of this terminal, as (DIRECTORY . NAME), NAME nil outside one.")


(defvar-local drover-claude-code-ide--submitting nil
  "Non-nil while text typed in this terminal waits to be submitted.")

(defvar-local drover-claude-code-ide--effort nil
  "The effort drover last set in this terminal, a symbol, or nil.
Its transcript tells it from the next answer only.  It is `unknown' once
drover switched the model, which may run at another effort.")

(defvar-local drover-claude-code-ide--closing nil
  "Timer closing what a command given up shows in this terminal, or nil.
See `drover-claude-code-ide--close-dialog'.")

(defun drover-claude-code-ide--terminal-p (buffer)
  "Return non-nil when BUFFER is live and in a terminal mode.
See `drover-claude-code-ide-terminal-modes'."
  (and (buffer-live-p buffer)
       (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                drover-claude-code-ide-terminal-modes)))

(defun drover-claude-code-ide--live-p (mcp-session)
  "Return the live terminal of claude-code-ide's MCP-SESSION, or nil.
A session whose process died is gone, though claude-code-ide may not
have cleaned it up yet."
  (let ((buffer (claude-code-ide-mcp-session-buffer mcp-session))
        (process (claude-code-ide-mcp-session-process mcp-session)))
    (and (buffer-live-p buffer)
         (or (null process) (process-live-p process))
         buffer)))

(defun drover-claude-code-ide--tracked ()
  "Return the live sessions claude-code-ide tracks, as (BUFFER . MCP-SESSION)."
  (delq nil (mapcar (lambda (mcp-session)
                      (when-let* ((buffer (drover-claude-code-ide--live-p mcp-session)))
                        (cons buffer mcp-session)))
                    (claude-code-ide-mcp--active-sessions))))

(defun drover-claude-code-ide--orphan-p (buffer)
  "Return non-nil when BUFFER is a Claude terminal claude-code-ide does not track.
It is a live terminal whose name matches
`drover-claude-code-ide-buffer-regexp' and whose process runs."
  (and (drover-claude-code-ide--terminal-p buffer)
       (string-match-p drover-claude-code-ide-buffer-regexp (buffer-name buffer))
       (process-live-p (get-buffer-process buffer))))

(defun drover-claude-code-ide--claude-buffer-p (buffer)
  "Return non-nil when BUFFER is the terminal of a Claude Code session."
  (or (assq buffer (drover-claude-code-ide--tracked))
      (drover-claude-code-ide--orphan-p buffer)))

(defun drover-claude-code-ide--buffers ()
  "Return the terminals of Claude Code sessions, as (BUFFER . MCP-SESSION).
MCP-SESSION is claude-code-ide's session, nil for an untracked terminal.
Tracked sessions come first."
  (let ((tracked (drover-claude-code-ide--tracked)))
    (append tracked
            (mapcan (lambda (buffer)
                      (and (not (assq buffer tracked))
                           (drover-claude-code-ide--orphan-p buffer)
                           (list (cons buffer nil))))
                    (buffer-list)))))

(defun drover-claude-code-ide--mcp-session (buffer)
  "Return claude-code-ide's live session of terminal BUFFER, or nil."
  (cdr (assq buffer (drover-claude-code-ide--tracked))))

(defun drover-claude-code-ide--directory (buffer)
  "Return the directory of the session of terminal BUFFER.
It is the project directory of claude-code-ide's session, else the
terminal's directory."
  (file-name-as-directory
   (expand-file-name
    (or (when-let* ((mcp-session (drover-claude-code-ide--mcp-session buffer)))
          (claude-code-ide-mcp-session-project-dir mcp-session))
        (buffer-local-value 'default-directory buffer)))))

(defun drover-claude-code-ide--project-name (buffer directory)
  "Return the name of the project of DIRECTORY, the directory of BUFFER, or nil.
It is kept in BUFFER: finding a project may walk a slow file system."
  (with-current-buffer buffer
    (let ((cached drover-claude-code-ide--project))
      (if (equal (car cached) directory)
          (cdr cached)
        (let ((name (when-let* ((project (project-current nil directory)))
                      (project-name project))))
          (setq drover-claude-code-ide--project (cons directory name))
          name)))))

(defun drover-claude-code-ide--title (buffer)
  "Return the title of the session of terminal BUFFER, as its name tells.
It is the buffer name without `drover-claude-code-ide-buffer-regexp',
the title of a session whose conversation records none yet."
  (let* ((name (buffer-name buffer))
         (title (if (string-match drover-claude-code-ide-buffer-regexp name)
                    (string-trim (concat (substring name 0 (match-beginning 0))
                                         (substring name (match-end 0))))
                  name)))
    (if (string-empty-p title) name title)))

(defun drover-claude-code-ide--token-buffer (token)
  "Return the live terminal whose session's identifier is TOKEN, or nil.
Only the terminals claude-code-ide tracks and those in a terminal mode
are asked: reading a variable in a buffer where it is not local searches
every variable local there, hundreds in an Org buffer, and the lists ask
for the buffer of every session they draw."
  (let ((tracked (drover-claude-code-ide--tracked)))
    (seq-find (lambda (buffer)
                (and (or (assq buffer tracked) (drover-claude-code-ide--terminal-p buffer))
                     (equal (buffer-local-value 'drover-claude-code-ide--token buffer) token)))
              (buffer-list))))

(defun drover-claude-code-ide--buffer (session)
  "Return the live terminal of SESSION, or nil."
  (drover-claude-code-ide--token-buffer (drover-session-id session)))

(defun drover-claude-code-ide--live-buffer (session)
  "Return the live terminal of SESSION, signalling a `user-error' when gone."
  (or (drover-claude-code-ide--buffer session)
      (user-error "%s is gone" (drover-session-display-title session))))

;;;; Session identifiers

(defun drover-claude-code-ide--uuid ()
  "Return a random version 4 UUID, as Claude Code names its sessions."
  (format "%04x%04x-%04x-4%03x-%04x-%04x%04x%04x"
          (random #x10000) (random #x10000) (random #x10000) (random #x1000)
          (logior #x8000 (random #x4000))
          (random #x10000) (random #x10000) (random #x10000)))

(defun drover-claude-code-ide-live-session-id (&optional buffer)
  "Return the identifier of the session terminal BUFFER runs, or nil.
BUFFER defaults to the current one.  It is the one the CLI records for
the terminal's process (see `drover-claude-code-pid-session-id'), else
`drover-claude-code-ide-session-id', so that a session resumed,
continued or switched within the CLI is followed; nothing is guessed."
  (with-current-buffer (or buffer (current-buffer))
    (let* ((pid (drover-claude-code-ide--pid))
           (id (and (integerp pid) (drover-claude-code-pid-session-id pid))))
      (when id
        (setq-local drover-claude-code-ide-session-id id))
      drover-claude-code-ide-session-id)))

(defun drover-claude-code-ide--pid ()
  "Return the PID of the current terminal's live process, or nil."
  (let ((process (get-buffer-process (current-buffer))))
    (when (process-live-p process)
      ;; Ghostel's buffer process may only stand in for its program.
      (or (bound-and-true-p ghostel--pid) (process-id process)))))

(defun drover-claude-code-ide-current-session-id (&optional buffer)
  "Return the identifier of the session terminal BUFFER runs, or a guess, or nil.
BUFFER defaults to the current one.  It is
`drover-claude-code-ide-live-session-id', else the newest transcript of
the terminal's directory."
  (let ((buffer (or buffer (current-buffer))))
    (or (drover-claude-code-ide-live-session-id buffer)
        (and (drover-claude-code-ide--claude-buffer-p buffer)
             (drover-claude-code-newest-session-id (drover-claude-code-ide--directory buffer))))))

;;;; Learning the session of a new terminal

(defvar drover-claude-code-ide--watchers nil
  "Timers looking for the conversations of new terminals.")

(defun drover-claude-code-ide--transcripts (buckets)
  "Return the names of the transcripts in directories BUCKETS."
  (seq-uniq (mapcan (lambda (bucket)
                      (and (file-directory-p bucket)
                           (directory-files bucket nil "\\.jsonl\\'")))
                    buckets)))

(defun drover-claude-code-ide--capture-session-id (buffer directory)
  "Learn the conversation of BUFFER, a terminal Claude Code started in DIRECTORY.
Every `drover-claude-code-ide--capture-interval' seconds, the CLI's
record of the terminal's process is read (see
`drover-claude-code-ide-live-session-id'), and the transcripts of
DIRECTORY are listed, in each subdirectory of transcripts of its
spellings (see `drover-claude-code-buckets'): one transcript new since
the start is the session's, never one of several, which concurrent
sessions may have created.  The search stops once the session is
known, when the terminal exits, or after
`drover-claude-code-ide--capture-timeout' seconds."
  (let* ((buckets (drover-claude-code-buckets directory))
         (before (drover-claude-code-ide--transcripts buckets))
         (deadline (+ (float-time) drover-claude-code-ide--capture-timeout))
         (timer nil))
    (setq timer
          (run-with-timer
           drover-claude-code-ide--capture-interval drover-claude-code-ide--capture-interval
           (lambda ()
             (condition-case err
                 (when (drover-claude-code-ide--capture-step buffer buckets before deadline)
                   (drover-claude-code-ide--stop-watching timer))
               (error
                (drover-claude-code-ide--stop-watching timer)
                (drover-warn "Cannot learn the session of %s: %s"
                             (if (buffer-live-p buffer) (buffer-name buffer) "a Claude terminal")
                             (drover-error-message err)))))))
    (push timer drover-claude-code-ide--watchers)
    timer))

(defun drover-claude-code-ide--capture-step (buffer buckets before deadline)
  "Look once for the conversation of terminal BUFFER; return non-nil when done.
BUCKETS are the directories of its transcripts, BEFORE the transcripts
there when it started, DEADLINE the time to give up at."
  (cond
   ((or (not (buffer-live-p buffer))
        (buffer-local-value 'drover-claude-code-ide-session-id buffer)
        (not (process-live-p (get-buffer-process buffer)))
        (> (float-time) deadline))
    t)
   ((drover-claude-code-ide-live-session-id buffer)
    (drover-backend-changed 'claude-code-ide)
    (drover-models-changed 'claude-code)
    t)
   (t
    (let ((new (seq-difference (drover-claude-code-ide--transcripts buckets) before)))
      (when (= (length new) 1)
        (with-current-buffer buffer
          (setq-local drover-claude-code-ide-session-id (file-name-base (car new))))
        (drover-backend-changed 'claude-code-ide)
        ;; By its first transcript, the CLI refreshed its catalog if stale.
        (drover-models-changed 'claude-code)
        t)))))

(defun drover-claude-code-ide--stop-watching (timer)
  "Cancel TIMER, looking for the conversation of a terminal."
  (cancel-timer timer)
  (setq drover-claude-code-ide--watchers (delq timer drover-claude-code-ide--watchers)))

(defun drover-claude-code-ide--track-terminal (create buffer-name working-dir &rest arguments)
  "Create a Claude terminal with CREATE, and learn its conversation.
CREATE is `claude-code-ide--create-terminal-session', called with
BUFFER-NAME, WORKING-DIR and ARGUMENTS; its value is returned.  A
--session-id in `claude-code-ide-cli-extra-flags' names the
conversation at once; otherwise it is looked for as it starts (see
`drover-claude-code-ide--capture-session-id')."
  (let ((result (apply create buffer-name working-dir arguments)))
    ;; Never let drover break the start of a session.
    (condition-case err
        (when-let* ((buffer (car-safe result))
                    ((buffer-live-p buffer)))
          (let ((flags (or claude-code-ide-cli-extra-flags "")))
            (with-current-buffer buffer
              (setq-local drover-claude-code-ide--created (float-time))
              (when (string-match drover-claude-code-ide--session-id-flag-regexp flags)
                (setq-local drover-claude-code-ide-session-id (downcase (match-string 1 flags)))))
            (unless (buffer-local-value 'drover-claude-code-ide-session-id buffer)
              (drover-claude-code-ide--capture-session-id buffer working-dir)))
          (drover-backend-changed 'claude-code-ide)
          (drover-claude-code-ide--watch-status)
          (drover-models-changed 'claude-code))
      (error (drover-warn "Cannot follow the new Claude terminal %s: %s"
                          buffer-name (drover-error-message err))))
    result))

;;;; Statuses

(defcustom drover-claude-code-ide-status-interval 2
  "Seconds between looks at the live process records of Claude terminals.
One timer follows all terminals, hidden ones too, reading a record only
when its file changed.  Nil leaves status tracking to terminal events."
  :type '(choice (const :tag "Terminal events alone" nil) (number :tag "Seconds"))
  :group 'drover)

(defvar drover-claude-code-ide--status-timer nil
  "Timer following the live process records of Claude terminals, or nil.")

(defun drover-claude-code-ide--watch-status ()
  "Start following live process records, unless already followed."
  (when (and drover-claude-code-ide-status-interval
             (not (timerp drover-claude-code-ide--status-timer)))
    (let ((interval (max 0.1 drover-claude-code-ide-status-interval)))
      (setq drover-claude-code-ide--status-timer
            (run-at-time interval interval #'drover-claude-code-ide--poll-status)))))

(defun drover-claude-code-ide--stop-status ()
  "Stop following live process records."
  (when (timerp drover-claude-code-ide--status-timer)
    (cancel-timer drover-claude-code-ide--status-timer))
  (setq drover-claude-code-ide--status-timer nil))

(defvar-local drover-claude-code-ide--entries nil
  "The program status records this terminal's status followed when last noted.")

(defvar-local drover-claude-code-ide--state nil
  "The program status state of this terminal when last noted, or nil.")

(defvar-local drover-claude-code-ide--since nil
  "Time, as a float, at which this terminal's state began, or nil.")

(defvar-local drover-claude-code-ide--activity nil
  "Time, as a float, of the last status change of a turn of this terminal, or nil.
A turn working, waiting for the user, ending, or the terminal leaving
one; not the status the CLI tells as it starts, idle, which opening a
conversation again tells too: the conversation did nothing then.")

(defvar-local drover-claude-code-ide--seen nil
  "Non-nil when the user saw the turn this terminal's state ended.")

(defvar-local drover-claude-code-ide--work nil
  "How this terminal stood as its latest work began, until settled, or nil.
A plist of :id, the conversation then; :start, when the work began;
:state, :since, :activity and :seen, the terminal's before it; and
:end, when it ended, once it did.  Work the CLI did of its own,
compacting the conversation as it sat idle, is no turn: the terminal
stands again as it did before (see `drover-claude-code-ide--settle').")

(defvar-local drover-claude-code-ide--background nil
  "The work this terminal's ended turn left running when last noted, or nil.
See `drover-claude-code-ide--left-running'.")

(defvar-local drover-claude-code-ide--turn-ended nil
  "How the newest turn of this terminal's conversation ended, as last read, or nil.
A cons (ID . END): END is what `drover-claude-code-transcripts-turn-ended'
told of conversation ID the last time it read the transcript up to
date, while the CLI worked with work running in the background.")

(defconst drover-claude-code-ide--settle-wait 2
  "Seconds ended work waits for its transcript to tell whether it was a turn.
The CLI records a turn's prompt as the turn starts, and a compaction
before it reports its end: this is for a transcript read late.")

(defun drover-claude-code-ide--records ()
  "Return the program status records of the current terminal, newest first."
  (bound-and-true-p ghostel-program-status))

(defun drover-claude-code-ide--governing (records)
  "Return the entries of program status RECORDS a session's status follows.
As Ghostel's mode line: the `blocked' and `error' records, wherever they
are, else the root record, the program's own.  RECORDS are
`ghostel-program-status' entries, (ID . RECORD), newest first."
  (or (seq-filter (lambda (entry) (memq (plist-get (cdr entry) :state) '(blocked error)))
                  records)
      (when-let* ((root (assoc "" records)))
        (list root))))

(defun drover-claude-code-ide--live ()
  "Return the current terminal's governing records and the work left running.
The value is (ENTRIES . BACKGROUND).  ENTRIES are the governing records,
including its live process: requests take precedence over errors, then
work.  Terminal records give the details first.  The process adds work
and requests OSC does not tell, never a completion or its
acknowledgment, which remain the terminal's.  Work the CLI runs in the
background once its turn ended is no turn: ENTRIES are then the turn's
end, and BACKGROUND that work (see `drover-claude-code-ide--left-running')."
  (let* ((records (drover-claude-code-ide--records))
         (entries (drover-claude-code-ide--governing records))
         (terminal-state (drover-claude-code-ide--state-of entries))
         (record (drover-claude-code-pid-session (drover-claude-code-ide--pid)))
         (status (or (alist-get 'status record) (alist-get 'state record)))
         (state (drover-claude-code-run-state status))
         (live (cond ((eq terminal-state 'blocked) entries)
                     ((eq state 'blocked)
                      (let ((waiting (alist-get 'waitingFor record)))
                        (list (list "process" :state 'blocked
                                    :kind (drover-claude-code-wait-kind waiting)
                                    :msg (or (drover-bound-line waiting) "Waiting for input")))))
                     ((eq terminal-state 'error) entries)
                     ((eq state 'working)
                      (if (eq terminal-state 'working)
                          entries
                        (list (list "process" :state 'working
                                    :msg (if (equal status "shell") "Waiting for background shell" "Working")))))
                     (t entries))))
    (if (eq (drover-claude-code-ide--state-of live) 'working)
        (or (drover-claude-code-ide--left-running
             records status (let ((started (alist-get 'startedAt record)))
                              (and (numberp started) (/ started 1000.0))))
            (list live))
      (setq-local drover-claude-code-ide--turn-ended nil)
      (list live))))

(defun drover-claude-code-ide--background-work (records status &optional started)
  "Return the work the CLI runs in the background, one line each, oldest first.
RECORDS are the terminal's program status records, newest first: each
working but the root, the program's own, is a task of the CLI's, a
subagent or a shell, which its title names.  A terminal without any,
vterm's or eat's, has its conversation's transcript tell the tasks the
CLI's process, which STARTED at that float time, began and did not end
\(see `drover-claude-code-transcripts-background').  STATUS, the process
record's, is \"shell\" while a shell runs in the background."
  (or (nreverse (seq-keep (lambda (entry)
                            (and (not (equal (car entry) ""))
                                 (eq (plist-get (cdr entry) :state) 'working)
                                 (or (drover-bound-line (plist-get (cdr entry) :title))
                                     "background task")))
                          records))
      (and (null records) started drover-claude-code-ide-session-id
           (drover-claude-code-transcripts-background drover-claude-code-ide-session-id started))
      (and (equal status "shell") (list "background shell"))))

(defun drover-claude-code-ide--left-running (records status &optional started)
  "Return (ENTRIES . BACKGROUND) of a turn ended with work left running, or nil.
The CLI works on as its turn ends while work it began in the background
runs, a subagent or a shell, which RECORDS, the terminal's program
status records, and STATUS, its process record's, of a process STARTED
at that float time, tell (see `drover-claude-code-ide--background-work').
It waits for that work, as it would for the user: once the work reports
back, its agent goes on with the report, in a turn of its own.  The
turn ended when the conversation's transcript tells so, or when STATUS
is \"shell\", which the CLI tells only once no turn runs.  ENTRIES are
then a record of that end, done, or an error as an error of the API
ended it, and BACKGROUND is the work.  A transcript changed since read
tells nothing yet: the terminal stands as it did when last read (see
`drover-claude-code-ide--turn-ended'), so that a turn the CLI began
since never shows as ended."
  (let ((work (drover-claude-code-ide--background-work records status started))
        (id drover-claude-code-ide-session-id))
    (if (not (and work id))
        (setq-local drover-claude-code-ide--turn-ended nil)
      (let ((told (drover-claude-code-transcripts-turn-ended id)))
        (cond ((not (eq told 'unknown))
               (setq-local drover-claude-code-ide--turn-ended (cons id told)))
              ((not (equal (car drover-claude-code-ide--turn-ended) id))
               (setq-local drover-claude-code-ide--turn-ended nil)))))
    (when-let* ((work)
                (ended (or (and id (equal (car drover-claude-code-ide--turn-ended) id)
                                (cdr drover-claude-code-ide--turn-ended))
                           (and (equal status "shell") '(:outcome done)))))
      (cons (list (list "ended"
                        :state (if (eq (plist-get ended :outcome) 'failed) 'error 'done)
                        :msg (plist-get ended :error)))
            work))))

(defun drover-claude-code-ide--state-of (entries)
  "Return the state the governing ENTRIES stand for, a symbol.
A `blocked' entry wins over an `error' one; without entries, `idle'."
  (let ((states (mapcar (lambda (entry) (plist-get (cdr entry) :state)) entries)))
    (cond ((memq 'blocked states) 'blocked)
          ((memq 'error states) 'error)
          (t (or (car states) 'idle)))))

(defun drover-claude-code-ide--note-status (seen)
  "Note the program status of the current terminal, SEEN by the user or not.
When the records its status follows changed, the state's start is noted
when it changed, the time of a turn's activity too (see
`drover-claude-code-ide--activity'), and the turn is unseen unless SEEN;
work beginning or ending is noted (see `drover-claude-code-ide--note-work').
SEEN non-nil marks the state seen whatever changed, and the turn before
work not yet ended: the terminal shows it while the CLI works of its
own."
  (pcase-let ((`(,entries . ,background) (drover-claude-code-ide--live)))
    (setq-local drover-claude-code-ide--background background)
    (unless (equal entries drover-claude-code-ide--entries)
      (let ((state (drover-claude-code-ide--state-of entries))
            (before (or drover-claude-code-ide--state 'idle))
            (now (float-time)))
        (unless (eq state before)
          (drover-claude-code-ide--note-work before state now)
          (setq-local drover-claude-code-ide--since now))
        (when (or (not (eq state 'idle)) (memq before '(working blocked)))
          (setq-local drover-claude-code-ide--activity now))
        (setq-local drover-claude-code-ide--entries entries)
        (setq-local drover-claude-code-ide--state state)
        (setq-local drover-claude-code-ide--seen nil)))
    (when seen
      (setq-local drover-claude-code-ide--seen t)
      (when-let* ((work drover-claude-code-ide--work)
                  ((not (plist-get work :end))))
        (setq-local drover-claude-code-ide--work (plist-put (copy-sequence work) :seen t))))))

(defvar-local drover-claude-code-ide--keyed nil
  "The user's last key in this terminal that may give the CLI its turn, or nil.
A list (TIME KEY PEER): KEY `return' or `digit', PEER the name of the
peer whose user typed it in a mirror, else nil (see
`drover-claude-code-ide--note-key' and
`drover-claude-code-ide--note-peer-input').")

(defconst drover-claude-code-ide--handed-wait 3
  "Seconds after a key within which work the CLI starts is the turn it gave.
The status interval is added (see `drover-claude-code-ide-status-interval'):
a status read from the process records comes that late.")

(defun drover-claude-code-ide--note (key)
  "Note KEY, `return' or `digit', typed in the current terminal now; nil forgets.
The peer whose user typed it, if any, is noted with it (see
`drover-input-peer')."
  (setq-local drover-claude-code-ide--keyed (and key (list (float-time) key drover-input-peer))))

(defun drover-claude-code-ide--note-key ()
  "Note a key the user presses in the current terminal, for the turn it may give.
For `pre-command-hook', local to terminals.  The CLI tells no prompt
submitted nor request answered, only that it works: RET pressed alone
may submit either, a digit pressed alone answer a request, so those
are noted, and the work starting soon after is the turn they gave (see
`drover-claude-code-ide--note-handed-back').  Any other key the
terminal's own keymap binds forgets it: the user went on typing there.
Keys bound elsewhere, as those selecting another window or RET quoting
in drover's prompt (`drover-claude-code-ide-quote'), leave it, and
keys of a longer sequence, as drover's prompt's, are not the
terminal's: drover tells of its own sends."
  (drover-with-reporting "Claude terminal keys"
    (let* ((keys (this-command-keys-vector))
           (key (and (length= keys 1) (aref keys 0))))
      (cond ((eq this-command #'drover-claude-code-ide-quote))
            ((memq key '(return kp-enter ?\r))
             (drover-claude-code-ide--note 'return))
            ((and (characterp key) (<= ?1 key ?9))
             (drover-claude-code-ide--note 'digit))
            ((and drover-claude-code-ide--keyed (current-local-map)
                  (commandp (lookup-key (current-local-map) keys)))
             (drover-claude-code-ide--note nil))))))

(defun drover-claude-code-ide--note-peer-input (kind value)
  "Note input of KIND and VALUE a peer's user typed in the current terminal.
For `drover-peer-input-functions', local to terminals: what a mirror
sends runs no command here, so `drover-claude-code-ide--note-key' never
sees it.  RET, or a digit alone, is noted as that function notes it,
with the peer, which is told of the turn it gives; any other input
forgets it, the user going on typing there."
  (drover-with-reporting "Claude terminal keys"
    (drover-claude-code-ide--note
     (pcase kind
       ('key (and (member value '("RET" "<return>" "<kp-enter>")) 'return))
       ('string (cond ((member value '("\r" "\n")) 'return)
                      ((and (length= value 1) (<= ?1 (aref value 0) ?9)) 'digit)))))))

(defun drover-claude-code-ide--note-handed-back (before now)
  "Note the turn the user's last key gave the current terminal's session, if any.
Its state goes from BEFORE to working at NOW.  From a request, RET or a
digit answered it; otherwise RET submitted a prompt.  The session is
told of from a timer, out of the status being read, to the peer whose
user typed the key when one did (see `drover-input-peer')."
  (when-let* ((keyed drover-claude-code-ide--keyed)
              ;; As an older drover noted it, (TIME . KEY): gone soon.
              ((consp (cdr keyed)))
              ((<= (- now (car keyed))
                   (+ drover-claude-code-ide--handed-wait (or drover-claude-code-ide-status-interval 0))))
              ((or (eq before 'blocked) (eq (nth 1 keyed) 'return))))
    (setq-local drover-claude-code-ide--keyed nil)
    (let ((peer (nth 2 keyed)))
      (drover-claude-code-ide--later
       (current-buffer) 0
       (lambda ()
         (when-let* ((session (drover-claude-code-ide--buffer-session)))
           (let ((drover-input-peer peer))
             (drover-note-handed-off session (if (eq before 'blocked) 'answer 'prompt) 'front-end))))))))

(defun drover-claude-code-ide--note-work (before state now)
  "Note work beginning or ending in the current terminal at NOW.
Its state goes from BEFORE to STATE.  Work beginning while no turn runs
notes how the terminal stood (see `drover-claude-code-ide--work'); a
request to the user drops that, being a turn's.  Work ending notes its
end and has its transcript looked at at once, and again once
`drover-claude-code-ide--settle-wait' passed, the session listed anew
then, so that `drover-claude-code-ide--settle' learns what it was.
Work beginning soon after a key of the user's is a turn the key gave
\(see `drover-claude-code-ide--note-handed-back')."
  (when (and (eq state 'working) (memq before '(idle done error blocked)))
    (drover-claude-code-ide--note-handed-back before now))
  (cond
   ((eq state 'blocked)
    (setq-local drover-claude-code-ide--work nil))
   ((and (eq state 'working) (memq before '(idle done error)))
    (setq-local drover-claude-code-ide--work
                (list :id drover-claude-code-ide-session-id :start now :state before
                      :since drover-claude-code-ide--since :activity drover-claude-code-ide--activity
                      :seen drover-claude-code-ide--seen)))
   ((and (eq before 'working) drover-claude-code-ide--work
         (not (plist-get drover-claude-code-ide--work :end)))
    (if-let* ((id (plist-get drover-claude-code-ide--work :id)))
        (let ((token drover-claude-code-ide--token))
          (setq-local drover-claude-code-ide--work (append drover-claude-code-ide--work (list :end now)))
          (drover-claude-code-transcripts-check id)
          (drover-claude-code-ide--later (current-buffer) drover-claude-code-ide--settle-wait
                                         (lambda ()
                                           (drover-claude-code-transcripts-check id)
                                           (drover-backend-changed 'claude-code-ide token))))
      (setq-local drover-claude-code-ide--work nil)))))

(defun drover-claude-code-ide--settle ()
  "Settle the work the current terminal ended; return non-nil while it cannot.
What the work was, its transcript tells (see
`drover-claude-code-transcripts-work-between'): a compaction the CLI ran
of its own as the conversation sat idle leaves the terminal as it stood
before, its state's start, its last activity and whether its turn was
seen, its turn seen when none showed; a turn, or a conversation other
than the one the work began in, leaves it as its status tells.  While
the transcript tells neither, for `drover-claude-code-ide--settle-wait'
seconds after the work ended, the value is non-nil: the work is not
over, the session still works.  Past them, it was a turn."
  (when-let* ((work drover-claude-code-ide--work)
              (end (plist-get work :end)))
    (let ((told (and (equal (plist-get work :id) drover-claude-code-ide-session-id)
                     (drover-claude-code-transcripts-work-between
                      (plist-get work :id) (plist-get work :start) end))))
      (if (and (eq told 'quiet) (< (- (float-time) end) drover-claude-code-ide--settle-wait))
          t
        (when (eq told 'compaction)
          (setq-local drover-claude-code-ide--since (plist-get work :since))
          (setq-local drover-claude-code-ide--activity (plist-get work :activity))
          (setq-local drover-claude-code-ide--seen
                      (or drover-claude-code-ide--seen (plist-get work :seen)
                          (not (memq (plist-get work :state) '(done error))))))
        (setq-local drover-claude-code-ide--work nil)
        nil))))

(defun drover-claude-code-ide--poll-status ()
  "Follow live process records, reporting only terminals whose state changed."
  (drover-with-reporting "Claude process status"
    (let ((buffers (and drover-claude-code-ide-status-interval
                        (drover-claude-code-ide--buffers))))
      (unless buffers
        (drover-claude-code-ide--stop-status))
      (dolist (entry buffers)
        (with-current-buffer (car entry)
          (let ((before (list drover-claude-code-ide--entries drover-claude-code-ide--seen
                              drover-claude-code-ide-session-id drover-claude-code-ide--background)))
            (drover-claude-code-ide-live-session-id)
            (drover-claude-code-ide--note-status nil)
            (unless (equal before (list drover-claude-code-ide--entries drover-claude-code-ide--seen
                                        drover-claude-code-ide-session-id drover-claude-code-ide--background))
              (drover-backend-changed 'claude-code-ide drover-claude-code-ide--token))))))))

(defun drover-claude-code-ide--unseen-p ()
  "Return non-nil when the current terminal's turn ended unseen."
  (and (memq drover-claude-code-ide--state '(done error))
       (not drover-claude-code-ide--seen)))

(defun drover-claude-code-ide--status-changed (_id _old _new)
  "Note a change of the program status of the current terminal.
For `ghostel-program-status-functions'."
  (drover-with-reporting "Claude terminal"
    (drover-claude-code-ide--note-status nil)
    (when (drover-claude-code-ide--claude-buffer-p (current-buffer))
      (drover-backend-changed 'claude-code-ide))))

(defun drover-claude-code-ide--see (buffer)
  "Mark the turn terminal BUFFER ended seen, if it is not yet.
Drover asks it as the user looks at the terminal (see
`drover--see-looked-at')."
  (with-current-buffer buffer
    (drover-claude-code-ide--note-status nil)
    (when (drover-claude-code-ide--unseen-p)
      (drover-claude-code-ide--note-status t)
      (drover-backend-changed 'claude-code-ide))))

(defun drover-claude-code-ide--request (record)
  "Return the request a `blocked' program status RECORD stands for.
A permission tells the call that asks too, the tool's name and its
arguments, as the conversation of the current terminal records it (see
`drover-pending-call'): the terminal shows it, and tells drover a
message alone."
  (let ((kind (plist-get record :kind)))
    (append (list :kind (if (eq kind 'question) 'question 'permission)
                  :summary (or (plist-get record :msg)
                               (plist-get record :title)
                               (symbol-name (or kind 'permission))))
            (and (not (eq kind 'question))
                 (drover-pending-call 'claude-code drover-claude-code-ide-session-id)))))

(defun drover-claude-code-ide--status (buffer)
  "Return the status of terminal BUFFER, as (STATUS REQUESTS DETAIL BACKGROUND).
Work ended that its transcript does not tell yet works still, and work
the CLI did of its own leaves the status it found (see
`drover-claude-code-ide--settle').  A turn that ended with work left
running is done, or failed, then idle once seen, as any turn: BACKGROUND
is that work, which DETAIL tells unless it tells an error (see
`drover-claude-code-ide--left-running')."
  (with-current-buffer buffer
    (drover-claude-code-ide--note-status nil)
    (let* ((entries drover-claude-code-ide--entries)
           (records (mapcar #'cdr entries))
           (background drover-claude-code-ide--background)
           (detail (drover-background-detail background)))
      (pcase (if (drover-claude-code-ide--settle) 'settling drover-claude-code-ide--state)
        ;; Its records tell the end of work that may be no turn.
        ('settling (list 'working nil nil))
        ('blocked
         (list 'waiting
               (mapcar #'drover-claude-code-ide--request
                       (reverse (seq-filter (lambda (record) (eq (plist-get record :state) 'blocked))
                                            records)))
               nil))
        ('working
         (if-let* ((retry (and drover-claude-code-ide-session-id
                               (drover-claude-code-transcripts-retry drover-claude-code-ide-session-id))))
             (list 'retrying nil (drover-retry-detail (plist-get retry :attempt) (plist-get retry :at)
                                                      (plist-get retry :message)))
           (let ((record (car records)))
             (list 'working nil
                   (or (plist-get record :msg)
                       (when-let* ((progress (plist-get record :progress)))
                         (format "%d%%" progress)))))))
        ('done (list (if drover-claude-code-ide--seen 'idle 'done) nil detail background))
        ('error
         (if drover-claude-code-ide--seen
             (list 'idle nil detail background)
           (let ((record (seq-find (lambda (record) (eq (plist-get record :state) 'error)) records)))
             (list 'failed nil (or (plist-get record :msg) (plist-get record :title) detail) background))))
        (_ (list 'idle nil nil))))))

;;;; Sessions

(defun drover-claude-code-ide--session-of (buffer)
  "Return the `drover-session' of terminal BUFFER."
  (drover-claude-code-ide--watch-status)
  (let* ((directory (drover-claude-code-ide--directory buffer))
         (status (drover-claude-code-ide--status buffer)))
    (with-current-buffer buffer
      (unless drover-claude-code-ide--token
        (setq drover-claude-code-ide--token
              (format "terminal-%d" (cl-incf drover-claude-code-ide--counter))))
      (let* ((id (drover-claude-code-ide-live-session-id buffer))
             (times (drover-followed-times 'claude-code id drover-claude-code-ide--created
                                           drover-claude-code-ide--activity)))
        (apply #'drover-session-create
               :backend 'claude-code-ide
               :id drover-claude-code-ide--token
               :title (or (drover-recorded-title 'claude-code id)
                          (drover-claude-code-ide--title buffer))
               :directory directory
               :project (drover-claude-code-ide--project-name buffer directory)
               :branch (drover-git-branch directory)
               :status (nth 0 status)
               :requests (nth 1 status)
               :detail (nth 2 status)
               :background (nth 3 status)
               :since drover-claude-code-ide--since
               ;; A conversation resumed is as old as it is until a turn here.
               :updated (cdr times)
               :created (car times)
               :engine 'claude-code
               ;; Never a guess: drover merges sessions of one engine identifier.
               :engine-id id
               ;; Its model, effort, context and cache, which a terminal
               ;; does not tell, as its conversation records them.
               (drover-recorded-run 'claude-code id))))))

(defun drover-claude-code-ide--sessions ()
  "Return the sessions of the Claude terminals."
  (mapcar (lambda (entry) (drover-claude-code-ide--session-of (car entry)))
          (drover-claude-code-ide--buffers)))

(defun drover-claude-code-ide--session (id)
  "Return the session ID of a Claude terminal, or nil.
It is the record `drover-claude-code-ide--sessions' lists for the
terminal ID identifies, made alone: each reads files of its own, about a
millisecond on Windows, and the session at point is found this way as
the dispatch menu opens.  Nil once the terminal is gone or no longer
Claude's."
  (when-let* ((buffer (drover-claude-code-ide--token-buffer id))
              ((drover-claude-code-ide--claude-buffer-p buffer)))
    (drover-claude-code-ide--session-of buffer)))

(defun drover-claude-code-ide--buffer-session ()
  "Return the session of the current terminal, or nil when not Claude's."
  (when (drover-claude-code-ide--claude-buffer-p (current-buffer))
    (drover-claude-code-ide--session-of (current-buffer))))

;;;; Typing in terminals

(defun drover-claude-code-ide--leave-copy-mode ()
  "Leave vterm's copy mode in the current terminal, which input would confuse."
  (when (bound-and-true-p vterm-copy-mode)
    (vterm-copy-mode -1)))

(defun drover-claude-code-ide--type (string)
  "Type STRING in the current terminal."
  (cond ((derived-mode-p 'ghostel-mode) (ghostel-send-string string))
        ((derived-mode-p 'vterm-mode)
         (drover-claude-code-ide--leave-copy-mode)
         (vterm-send-string string))
        ((derived-mode-p 'eat-mode) (eat-term-send-string eat-terminal string))
        (t (error "%s is not a terminal drover knows" (buffer-name)))))

(defun drover-claude-code-ide--press (key)
  "Press KEY in the current terminal.
KEY is `return', `escape', `left', `right', `up', `down' or `backtab'
\(Shift+Tab)."
  (cond ((derived-mode-p 'ghostel-mode)
         (if (eq key 'backtab) (ghostel-send-key "tab" "shift") (ghostel-send-key (symbol-name key))))
        ((derived-mode-p 'vterm-mode)
         (drover-claude-code-ide--leave-copy-mode)
         (pcase key
           ('return (vterm-send-return))
           ((or 'backtab 'left 'right 'up 'down) (vterm-send-key (format "<%s>" key)))
           (_ (vterm-send-escape))))
        (t (drover-claude-code-ide--type (pcase key
                                           ('return "\r")
                                           ('backtab "\e[Z")
                                           ('left "\e[D")
                                           ('right "\e[C")
                                           ('up "\e[A")
                                           ('down "\e[B")
                                           (_ "\e"))))))

(defun drover-claude-code-ide--paste (text)
  "Paste TEXT in the current terminal, bracketed, so newlines do not submit it."
  (if (derived-mode-p 'ghostel-mode)
      (ghostel-paste-string text)
    (drover-claude-code-ide--type (concat "\e[200~" text "\e[201~"))))

(defconst drover-claude-code-ide--command-regexp
  "\\`\\(/[[:alnum:]][[:alnum:]:_-]*\\)\\([ \t\n]\\(?:.\\|\n\\)*\\)\\'"
  "Regexp matching a prompt that begins with a slash command, then more.
Its first group is the command, its second what follows it.")

(defun drover-claude-code-ide--put-prompt (text)
  "Put TEXT, a prompt, in the input of the current terminal, unsubmitted.
Pasted, bracketed, so that its newlines do not submit it; a prompt that
begins with a slash command and goes on, such as /threads before a
quote, has the command typed, then the rest pasted.  Claude Code makes
a paste of some 800 characters or a few lines a [Pasted text #N]
reference, and a prompt that begins with that reference runs no
command: it went to the model as text.  The command typed, the rest
pasted after it, the command runs, the whole rest its arguments."
  (if (string-match drover-claude-code-ide--command-regexp text)
      (let ((command (match-string 1 text))
            (rest (match-string 2 text)))
        (drover-claude-code-ide--type command)
        (drover-claude-code-ide--paste rest))
    (drover-claude-code-ide--paste text)))

(defun drover-claude-code-ide--later (buffer delay function)
  "Call FUNCTION in terminal BUFFER after DELAY seconds, unless BUFFER dies.
FUNCTION is called with no argument; what it signals is reported."
  (run-at-time delay nil
               (lambda ()
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (condition-case err
                         (funcall function)
                       (error (drover-warn "%s: %s" (buffer-name) (drover-error-message err)))))))))

;;;; Quoting from terminals

;; RET in a Claude terminal read rather than typed in quotes in drover's
;; prompt, as RET does in an OpenCode session's transcript.  The terminal
;; changes its local keymap with each input mode, and vterm's copy mode
;; is a minor mode of its own, so the binding goes in
;; `emulation-mode-map-alists', above both, filtered to read-only modes.

(defvar-local drover-claude-code-ide--quoting nil
  "Non-nil in terminals where RET may quote (see `drover-claude-code-ide-quote').")

(defun drover-claude-code-ide--reading-p ()
  "Return non-nil when the current terminal is read, its keys reaching no CLI.
That is Ghostel's copy or Emacs mode, or vterm's copy mode."
  (cond ((derived-mode-p 'ghostel-mode) (memq (bound-and-true-p ghostel--input-mode) '(copy emacs)))
        ((derived-mode-p 'vterm-mode) (bound-and-true-p vterm-copy-mode))))

(defun drover-claude-code-ide--link-at-point-p ()
  "Return non-nil when point is on a hyperlink of a Ghostel terminal.
RET opens it there, which this backend leaves to Ghostel.  Links whose
text has keys of its own need no check: a text's keymap comes before
`emulation-mode-map-alists'."
  (and (derived-mode-p 'ghostel-mode)
       (fboundp 'ghostel--uri-at-pos)
       (ghostel--uri-at-pos (point))))

(defun drover-claude-code-ide--quote-filter (command)
  "Return COMMAND when RET quotes in the current terminal, else nil.
It quotes in the terminal of a Claude Code session while read, off a
link; elsewhere RET is the terminal's own."
  (and drover-claude-code-ide--quoting
       (drover-claude-code-ide--reading-p)
       (not (drover-claude-code-ide--link-at-point-p))
       (drover-claude-code-ide--claude-buffer-p (current-buffer))
       command))

(defun drover-claude-code-ide-quote ()
  "Quote the region, else the line at point, of a terminal in drover's prompt.
As `drover-prompt-dwim' does, the quote linked to the session.  Bound to
RET while the terminal is read: in Ghostel's copy or Emacs mode, or
vterm's copy mode.  The terminal stays as it is, so that RET quotes
another line after.  A blank line gives nothing, and the echo area says
so."
  (interactive)
  (require 'drover-prompt)
  (let ((start (if (use-region-p) (region-beginning) (pos-bol)))
        (end (if (use-region-p) (region-end) (pos-eol))))
    (if (string-blank-p (buffer-substring-no-properties start end))
        (message "Nothing to quote here")
      (drover-prompt-add-context))))

(defvar drover-claude-code-ide-quote-map
  (let ((map (make-sparse-keymap))
        (item `(menu-item "" drover-claude-code-ide-quote
                          :filter ,#'drover-claude-code-ide--quote-filter)))
    (keymap-set map "RET" item)
    (keymap-set map "<return>" item)
    map)
  "Keymap of Claude Code's terminals, binding RET while they are read.")

(defvar drover-claude-code-ide--quote-maps
  `((drover-claude-code-ide--quoting . ,drover-claude-code-ide-quote-map))
  "Entry of `emulation-mode-map-alists' for `drover-claude-code-ide-quote-map'.")

;;;; Sending

(defun drover-claude-code-ide--render (buffer)
  "Draw the output terminal BUFFER holds back for want of a window.
Ghostel draws a terminal only while a window shows it, so the text of
one started hidden, as for a task or another host, would stay empty,
and the session never be ready.  Drover reads a terminal's text through
this first: what is pending is drawn then, as Ghostel draws a hidden
terminal for its exit hooks.  A terminal a window shows is left to
Ghostel's own redraws."
  (when (and (buffer-live-p buffer)
             (fboundp 'ghostel--commit-frame)
             (with-current-buffer buffer
               (and (derived-mode-p 'ghostel-mode)
                    (bound-and-true-p ghostel--pending-redraw)))
             (not (get-buffer-window buffer t)))
    (ghostel--commit-frame buffer)))

(defun drover-claude-code-ide-ready-p (buffer)
  "Return non-nil when the Claude Code interface in BUFFER reads input.
Its input caret (see `drover-claude-code-ide-input-regexp') shows only
once it does."
  (drover-claude-code-ide--render buffer)
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (save-excursion
           (goto-char (point-max))
           (re-search-backward drover-claude-code-ide-input-regexp nil t)))
       t))

(defun drover-claude-code-ide--takes-input-p (buffer)
  "Return non-nil when terminal BUFFER reads input and has nothing to submit.
It reads input once its caret shows (see `drover-claude-code-ide-ready-p')
and its live cursor, when the terminal tells one, sits in the input box:
a permission request or a question Claude Code shows takes the keys
typed, while the caret of the screen before it may still show above."
  (and (drover-claude-code-ide-ready-p buffer)
       (not (buffer-local-value 'drover-claude-code-ide--submitting buffer))
       (let ((box (drover-claude-code-ide--input-box buffer)))
         (or (null (plist-get box :cursor)) (plist-get box :box)))
       t))

(defun drover-claude-code-ide--once-input (buffer then else)
  "Call THEN once terminal BUFFER takes input, else ELSE with why not.
BUFFER is looked at every `drover-claude-code-ide--ready-interval'
seconds until it does (see `drover-claude-code-ide--takes-input-p'),
for `drover-claude-code-ide--ready-timeout' seconds at most.  ELSE gets
why it did not, `died' when BUFFER died first, `late' when the time was
up."
  (let ((deadline (+ (float-time) drover-claude-code-ide--ready-timeout))
        (timer nil))
    (cl-flet ((ready-p ()
                (condition-case nil
                    (drover-claude-code-ide--takes-input-p buffer)
                  (error nil))))
      (cond
       ((not (buffer-live-p buffer)) (funcall else 'died))
       ((ready-p) (funcall then))
       (t
        ;; Bytes written while the CLI starts reach it in one chunk, the
        ;; return included in the paste: wait for its input box.
        (setq timer
              (run-at-time
               drover-claude-code-ide--ready-interval drover-claude-code-ide--ready-interval
               (lambda ()
                 (drover-with-reporting "Claude terminal"
                   (cond
                    ((not (buffer-live-p buffer))
                     (cancel-timer timer)
                     (funcall else 'died))
                    ((ready-p)
                     (cancel-timer timer)
                     (funcall then))
                    ((> (float-time) deadline)
                     (cancel-timer timer)
                     (funcall else 'late))))))))))))

(defun drover-claude-code-ide--submit (buffer text)
  "Paste TEXT in terminal BUFFER, then submit it."
  (with-current-buffer buffer
    (setq-local drover-claude-code-ide--submitting t)
    (condition-case err
        (drover-claude-code-ide--put-prompt text)
      (error (setq-local drover-claude-code-ide--submitting nil)
             (signal (car err) (cdr err))))
    (drover-claude-code-ide--later
     buffer drover-claude-code-ide--submit-delay
     (lambda ()
       (setq-local drover-claude-code-ide--submitting nil)
       (drover-claude-code-ide--press 'return)))))

(defun drover-claude-code-ide-send-text (buffer text)
  "Submit TEXT as a prompt to the Claude Code session of terminal BUFFER.
TEXT is pasted, bracketed, then submitted, once the terminal takes
input (see `drover-claude-code-ide--once-input'); a terminal that dies
first, or does not take it in time, has it given up, with a message
saying the prompt is in the kill ring."
  (let ((name (if (buffer-live-p buffer) (buffer-name buffer) "The Claude terminal")))
    (drover-claude-code-ide--once-input
     buffer
     (lambda ()
       (condition-case err
           (drover-claude-code-ide--submit buffer text)
         (error (drover-warn "%s did not take the prompt: %s; it is in the kill ring"
                             name (drover-error-message err)))))
     (lambda (why)
       (if (eq why 'died)
           (drover-warn "%s died before the prompt was sent; it is in the kill ring" name)
         (drover-warn "%s was not ready after %ds; the prompt is in the kill ring"
                      name drover-claude-code-ide--ready-timeout))))))

(defun drover-claude-code-ide--send (session text token)
  "Submit TEXT as a prompt to SESSION, once it reads input, as TOKEN chose.
TOKEN is what `drover-pending-check' returned: for a session waiting on
its user, its request is dismissed first, or the prompt queued behind
it (see `drover-pending-deliver').  The backend's :send."
  (drover-pending-deliver
   session text token
   (lambda ()
     (if-let* ((buffer (drover-claude-code-ide--buffer session)))
         (drover-claude-code-ide-send-text buffer text)
       (drover-warn "%s died before the prompt was sent; it is in the kill ring"
                    (drover-session-display-title session))))))

(defun drover-claude-code-ide--dismiss (session then else)
  "Dismiss the request the terminal of SESSION shows, then call THEN, or ELSE.
Escape declines a permission request or a question, which Claude Code
tells its model as it ends the turn.  THEN is called once the input box
takes the keys again (see `drover-claude-code-ide--once-input'), ELSE
with a message when it does not.  The backend's :dismiss."
  (let ((buffer (drover-claude-code-ide--live-buffer session)))
    (with-current-buffer buffer
      (drover-claude-code-ide--press 'escape))
    (drover-claude-code-ide--once-input
     buffer then
     (lambda (why)
       (funcall else (if (eq why 'died)
                         "the terminal died"
                       (format "its input box did not come back within %ds"
                               drover-claude-code-ide--ready-timeout)))))))

;;;; Prompts sent later

(defun drover-claude-code-ide--cursor ()
  "Return the position of the current terminal's cursor, or nil."
  (cond ((and (derived-mode-p 'ghostel-mode) (fboundp 'ghostel-cursor-point)) (ghostel-cursor-point))
        ((and (derived-mode-p 'vterm-mode) (fboundp 'vterm--get-cursor-point))
         (vterm--get-cursor-point))))

(defconst drover-claude-code-ide--pill-regexp "\\[⧉ [^]\n]+\\][ \t]*"
  "Regexp matching the pill of the context Claude Code attaches to the next prompt.")

(defun drover-claude-code-ide--rule-p ()
  "Return non-nil when the current line is a rule of Claude Code's input box."
  (looking-at "[─━-]\\{3,\\}"))

(defun drover-claude-code-ide--draft-line (start limit)
  "Return the text of the current line of an input box from START, trimmed.
At most LIMIT characters; the box's indentation and the terminal's
padding go."
  (let* ((end (min (line-end-position) (+ start limit)))
         (text (buffer-substring-no-properties start end)))
    (string-trim-right (replace-regexp-in-string "\\`[ \u00a0]\\{1,2\\}" "" text))))

(defun drover-claude-code-ide--placeholder-p (from to)
  "Return non-nil when the text of the input box from FROM to TO is a placeholder.
FROM is where the cursor sits, at the start of the box's text: Claude
Code draws its placeholder there, dimmed, the cursor on its first
character, whereas text typed shows in the terminal's default colours.
A placeholder is text whose every character after the cursor's carries
a face."
  (let ((position (min (1+ from) to))
        (faced t))
    (while (and faced (< position to))
      (unless (or (memq (char-after position) '(?\s ?\u00a0))
                  (get-text-property position 'face)
                  (get-text-property position 'font-lock-face))
        (setq faced nil))
      (setq position (1+ position)))
    (and faced (< from to)
         (or (> to (1+ from))
             (get-text-property from 'face)
             (get-text-property from 'font-lock-face))
         t)))

(defun drover-claude-code-ide--dimmed-p (from to)
  "Return non-nil when the text from FROM to TO has characters, each in a face.
Spaces need none: Claude Code dims its placeholder and suggestions,
whereas text typed shows in the terminal's default colours."
  (let ((position from)
        (seen nil)
        (faced t))
    (while (and faced (< position to))
      (unless (memq (char-after position) '(?\s ?\u00a0))
        (setq seen t)
        (unless (or (get-text-property position 'face)
                    (get-text-property position 'font-lock-face))
          (setq faced nil)))
      (setq position (1+ position)))
    (and seen faced)))

(defun drover-claude-code-ide--box-at (cursor)
  "Return what the input box CURSOR sits in holds, in the current terminal.
The plist `drover-claude-code-ide--input-box' returns, from :box on;
nil when CURSOR sits in no box."
  (save-excursion
    (goto-char cursor)
    (beginning-of-line)
    (let ((lines 0)
          (caret nil))
      ;; Up to the caret's line, through no rule.
      (while (and (not caret) (< lines drover-claude-code-ide--draft-lines)
                  (not (drover-claude-code-ide--rule-p)))
        (if (looking-at drover-claude-code-ide-input-regexp)
            (setq caret (point))
          (setq lines (if (zerop (forward-line -1)) (1+ lines) drover-claude-code-ide--draft-lines))))
      (when (and caret
                 (save-excursion (and (zerop (forward-line -1)) (drover-claude-code-ide--rule-p))))
        (goto-char caret)
        (looking-at (concat drover-claude-code-ide-input-regexp
                            "\\(?:" drover-claude-code-ide--pill-regexp "\\)?"))
        (let* ((start (match-end 0))
               (limit drover-claude-code-ide--draft-limit)
               (first-end (min (line-end-position) (+ start limit)))
               (first (string-trim-right (buffer-substring-no-properties start first-end)))
               (texts (list first))
               (spanned 1)
               (closed nil))
          (setq limit (- limit (length first)))
          (forward-line 1)
          (while (and (not closed) (not (eobp))
                      (< (cl-incf lines) drover-claude-code-ide--draft-lines))
            (if (drover-claude-code-ide--rule-p)
                (setq closed (point))
              (setq spanned (1+ spanned))
              (when (> limit 0)
                (let ((line (drover-claude-code-ide--draft-line (point) limit)))
                  (push line texts)
                  (setq limit (- limit (length line) 1))))
              (forward-line 1)))
          (when (and closed (< cursor closed))
            (setq texts (nreverse texts))
            (let ((text (string-trim (string-join texts "\n"))))
              (list :box t :text text :lines spanned
                    :placeholder (and (not (string-empty-p text))
                                      (= cursor start)
                                      (seq-every-p #'string-empty-p (cdr texts))
                                      (drover-claude-code-ide--placeholder-p start first-end))
                    :dimmed (drover-claude-code-ide--dimmed-p start first-end)))))))))

(defun drover-claude-code-ide--input-box (buffer)
  "Return what the input box around the live cursor of terminal BUFFER holds.
The box is the one the live cursor sits in, between two rules, its
first line starting with the input caret (see
`drover-claude-code-ide-input-regexp'); an older screen's still in the
scrollback is not.  The value is a plist: :cursor, the cursor's
position, nil when the terminal tells none; :line, the start of the
line the cursor sits on, trimmed; :box, non-nil when the cursor sits in
such a box, and then :text, what the box holds as the screen shows it, a
line of the terminal per line, without the caret, the box's indentation
and the pill of the context Claude Code attaches to the next prompt, an
empty string when it holds nothing; :lines, how many lines of the
terminal the box's text spans; :placeholder, non-nil when :text is what
Claude Code shows, dimmed, in an empty box, its placeholder or its
suggestion of a next prompt (see
`drover-claude-code-ide--placeholder-p'); and :dimmed, non-nil when its
first line is all in faces.  A box of more than
`drover-claude-code-ide--draft-lines' lines is not read, and its text
is cut to `drover-claude-code-ide--draft-limit' characters."
  (drover-claude-code-ide--render buffer)
  (with-current-buffer buffer
    (let ((cursor (drover-claude-code-ide--cursor)))
      (if (not (and cursor (<= (point-min) cursor (point-max))))
          (list :cursor nil)
        (append (list :cursor cursor
                      :line (save-excursion
                              (goto-char cursor)
                              (drover-bound-line
                               (buffer-substring-no-properties
                                (line-beginning-position)
                                (min (line-end-position) (+ (line-beginning-position) 200)))
                               60)))
                (drover-claude-code-ide--box-at cursor))))))

(defun drover-claude-code-ide--box-empty-p (box)
  "Return non-nil when BOX, an input box, takes a prompt without touching a draft.
BOX is what `drover-claude-code-ide--input-box' returns: one line,
empty, or holding only what Claude Code shows in an empty box, dimmed,
which a paste replaces."
  (and (plist-get box :box)
       (= (plist-get box :lines) 1)
       (or (string-empty-p (plist-get box :text))
           (plist-get box :placeholder))
       t))

(defun drover-claude-code-ide-input-empty-p (buffer)
  "Return non-nil when the cursor of terminal BUFFER sits in an empty input box.
The box is one line, between two rules, starting with the input caret
\(see `drover-claude-code-ide-input-regexp').  The live cursor tells,
not the caret of an older screen still in the scrollback.  The context
Claude Code attaches to the next prompt, the file or lines selected in
Emacs, shows as a pill, [⧉ In NAME], at the start of the box: it is not
a draft, though what follows it is.  Nor are the placeholder and the
suggestion of a next prompt Claude Code shows, dimmed, in an empty box
\(see `drover-claude-code-ide-unsent-input')."
  (drover-claude-code-ide--box-empty-p (drover-claude-code-ide--input-box buffer)))

(defun drover-claude-code-ide-unsent-input (buffer)
  "Return what the input box of terminal BUFFER holds, unsent, or nil.
The box is the one the live cursor sits in (see
`drover-claude-code-ide--input-box'), its text read as the screen
shows it, without the caret, the box's indentation and the pill of the
context Claude Code attaches to the next prompt; nil when it is empty,
or holds the placeholder or the suggestion Claude Code shows in an
empty box (see `drover-claude-code-ide--placeholder-p')."
  (let ((box (drover-claude-code-ide--input-box buffer)))
    (when-let* (((plist-get box :box))
                (text (plist-get box :text))
                ((not (string-empty-p text)))
                ((not (plist-get box :placeholder))))
      (drover-bound-text text most-positive-fixnum drover-claude-code-ide--draft-limit))))

(defun drover-claude-code-ide--box-blocker (box)
  "Say why the input box BOX cannot take a prompt now, or nil when it can.
BOX is what `drover-claude-code-ide--input-box' returns.  The start of
the cursor's line or of what the box holds is told, so that a refusal
names its cause."
  (cond
   ((not (plist-get box :cursor)) "the terminal tells no cursor")
   ((not (plist-get box :box))
    (format "the cursor is not in the input box, but on %S" (or (plist-get box :line) "a blank line")))
   ((drover-claude-code-ide--box-empty-p box) nil)
   (t (format "the input box holds %s%s: %S"
              (if (plist-get box :dimmed) "dimmed text" "a draft")
              (if (> (plist-get box :lines) 1) (format " of %d lines" (plist-get box :lines)) "")
              (or (drover-bound-line (plist-get box :text) 40) "")))))

(defun drover-claude-code-ide--blocker (session)
  "Say why the terminal of SESSION cannot take a prompt now, or nil once it can.
It can once its cursor sits in an empty input box, so that no draft is
touched (see `drover-claude-code-ide-input-empty-p').  The backend's
:blocker."
  (let ((buffer (drover-claude-code-ide--buffer session)))
    (cond ((not buffer) "the terminal is gone")
          ((buffer-local-value 'drover-claude-code-ide--submitting buffer)
           "another prompt is being submitted")
          (t (drover-claude-code-ide--box-blocker (drover-claude-code-ide--input-box buffer))))))

(defun drover-claude-code-ide--deliver (session text then else)
  "Paste TEXT in the terminal of SESSION, submit it, then call THEN.
ELSE gets a message instead when the paste fails, or the terminal
exits before the return that submits it, with t, since nothing went;
when pressing return fails, the message alone.  The backend's :submit."
  (let ((buffer (drover-claude-code-ide--buffer session))
        (failure nil))
    (if (not buffer)
        (funcall else "the terminal is gone" t)
      (with-current-buffer buffer
        (setq-local drover-claude-code-ide--submitting t)
        (condition-case err
            (drover-claude-code-ide--put-prompt text)
          (error (setq-local drover-claude-code-ide--submitting nil)
                 (setq failure (drover-error-message err)))))
      (if failure
          (funcall else failure t)
        (run-at-time
         drover-claude-code-ide--submit-delay nil
         (lambda ()
           (drover-with-reporting "Claude terminal"
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq-local drover-claude-code-ide--submitting nil)))
             (if (not (and (buffer-live-p buffer) (process-live-p (get-buffer-process buffer))))
                 (funcall else "the session exited before its prompt was submitted" t)
               (with-current-buffer buffer
                 (condition-case err
                     (drover-claude-code-ide--press 'return)
                   (error (setq failure (drover-error-message err)))))
               (if failure (funcall else failure) (funcall then))))))))))

;;;; Permission modes

(defun drover-claude-code-ide--mode (buffer)
  "Return the permission mode the footer of terminal BUFFER shows, or nil.
The mode is named as --permission-mode takes it, \"default\" when the
footer shows none (see `drover-claude-code-ide--mode-indicators'): the
footer is the few lines below the last input box.  Nil when no input
box shows, as while the CLI starts, or a dialog stands in its place."
  (drover-claude-code-ide--render buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (when (re-search-backward drover-claude-code-ide-input-regexp nil t)
        (let ((lines 0)
              (closed nil)
              (case-fold-search nil))
          (forward-line 1)
          (while (and (not closed) (not (eobp)) (< lines drover-claude-code-ide--draft-lines))
            (if (drover-claude-code-ide--rule-p)
                (setq closed t)
              (forward-line 1)
              (cl-incf lines)))
          (when closed
            (forward-line 1)
            (let ((end (save-excursion (forward-line drover-claude-code-ide--footer-lines) (point))))
              (if (re-search-forward drover-claude-code-ide--mode-regexp end t)
                  (cdr (assoc (match-string 1) drover-claude-code-ide--mode-indicators))
                "default"))))))))

(defun drover-claude-code-ide--switch-mode (buffer mode next &optional else)
  "Switch the session of terminal BUFFER to permission MODE, then call NEXT once.
MODE is named as --permission-mode takes it.  Shift+Tab cycles Claude
Code's permission modes, as its footer shows them (see
`drover-claude-code-ide--mode'): it is pressed until the footer shows
MODE, each time once the footer shows the mode the press before led to.
A footer showing no mode, the first mode again after a whole cycle, as
when MODE is not one this session offers, or no other mode
`drover-claude-code-ide--mode-timeout' seconds after a press, is
reported, and the session keeps the mode it then runs.  Prompts wait
meanwhile, as while /model switches the model.  ELSE, when given,
receives the failure string instead of NEXT being called."
  (let* ((name (buffer-name buffer))
         (first (drover-claude-code-ide--mode buffer))
         (shown first)
         (presses 0)
         (deadline nil)
         (timer nil)
         (finished nil))
    (cl-labels
        ((finish (&optional format-string &rest arguments)
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq-local drover-claude-code-ide--submitting nil)))
             (if (and format-string else)
                 (funcall else (apply #'drover-format-message format-string arguments))
               (when format-string (apply #'drover-warn format-string arguments))
               (funcall next))))
         (press ()
           (cl-incf presses)
           (setq deadline (+ (float-time) drover-claude-code-ide--mode-timeout))
           (with-current-buffer buffer
             (drover-claude-code-ide--press 'backtab)))
         (failed (err)
           (finish "Could not switch %s to %s mode: %s" name mode (drover-error-message err)))
         (look ()
           (drover-with-reporting "Claude terminal mode"
             (unless finished
               (let* ((failure nil)
                      (now (and (buffer-live-p buffer)
                                (condition-case err
                                    (drover-claude-code-ide--mode buffer)
                                  (error (setq failure err) nil)))))
                 (cond
                  ;; Its prompt reports that it died.
                  ((not (buffer-live-p buffer)) (finish "%s is gone" name))
                  (failure (failed failure))
                  ((equal now mode) (finish))
                  ((and now (not (equal now shown)))
                   (setq shown now)
                   (if (or (equal now first)
                           (>= presses (length drover-claude-code-ide--mode-indicators)))
                       (finish "%s offers no %s mode; it runs %s mode" name mode now)
                     (condition-case err (press) (error (failed err)))))
                  ((> (float-time) deadline)
                   (finish "%s showed no other mode after Shift+Tab; it runs %s mode, not %s"
                           name shown mode))))))))
      (cond
       ((null first) (finish "%s shows no permission mode; keeping its current mode" name))
       ((equal first mode) (finish))
       (t
        (with-current-buffer buffer
          ;; The prompt must not reach the interface before it switched.
          (setq-local drover-claude-code-ide--submitting t))
        (condition-case err
            (progn
              (press)
              (setq timer (run-at-time drover-claude-code-ide--mode-interval
                                       drover-claude-code-ide--mode-interval #'look)))
          (error (failed err))))))))

;;;; Efforts

(defun drover-claude-code-ide--effort-slider (buffer)
  "Return what the effort slider terminal BUFFER shows tells, or nil without one.
Claude Code shows it for /effort: a track with a mark, the efforts named
below it, then the keys it takes; in a narrow terminal, the effort alone
instead of the track (see
`drover-claude-code-ide--effort-compact-regexp').  The value is a plist:
:levels, the efforts it offers, lowest first, nil when it shows one
alone, :at, the one its mark is at, and :key, the key, `s' or `return',
that sets it for this session only (see
`drover-claude-code-ide--effort-key-regexp')."
  (drover-claude-code-ide--render buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (let* ((case-fold-search nil)
             (start (save-excursion (forward-line (- drover-claude-code-ide--dialog-lines)) (point)))
             (key (and (re-search-backward drover-claude-code-ide--effort-key-regexp start t)
                       (if (equal (match-string 1) "s") 's 'return))))
        (when (and key (re-search-backward "^  Effort[ \t]*$" start t))
          (let ((title (point))
                (end (save-excursion (re-search-forward drover-claude-code-ide--effort-key-regexp nil t))))
            (cond
             ((re-search-forward "^[ \t]*\\(─*\\)▲\\(─*\\)" end t)
              (when-let* ((levels (drover-claude-code-ide--effort-levels-below)))
                (list :levels (mapcar #'car levels) :at (car (seq-find #'cdr levels)) :key key)))
             ((progn (goto-char title)
                     (re-search-forward drover-claude-code-ide--effort-compact-regexp end t))
              (list :levels nil :at (or (match-string-no-properties 1) (match-string-no-properties 2))
                    :key key)))))))))

(defun drover-claude-code-ide--effort-levels-below ()
  "Return the efforts named below the track of the slider just matched.
Each is (EFFORT . MARKED), lowest first, MARKED non-nil for the one
nearest the mark.  What stands right of the track is no effort.  The
match data tells the track: group 1 is what comes before the mark, group
2 what comes after it."
  (let* ((first (save-excursion (goto-char (match-beginning 1)) (current-column)))
         (mark (save-excursion (goto-char (match-end 1)) (current-column)))
         (last (save-excursion (goto-char (match-end 2)) (current-column)))
         (levels nil))
    (forward-line 1)
    (while (re-search-forward "[a-z]+" (line-end-position) t)
      (let ((from (save-excursion (goto-char (match-beginning 0)) (current-column)))
            (to (current-column)))
        (when (and (>= from first) (<= to last))
          (push (cons (match-string-no-properties 0) (abs (- (/ (+ from to -1) 2.0) mark))) levels))))
    (let ((nearest (and levels (apply #'min (mapcar #'cdr levels)))))
      (nreverse (mapcar (lambda (level) (cons (car level) (= (cdr level) nearest))) levels)))))

(defun drover-claude-code-ide--effort-told (buffer)
  "Return what terminal BUFFER last told of an effort, as (KIND . EFFORT), or nil.
KIND is `asks' while Claude Code asks whether to change it (see
`drover-claude-code-ide--effort-asks-regexp'), EFFORT the one the answer
selected switches to, nil when that is not yes, and `set' once it said
it set EFFORT."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (let ((case-fold-search nil)
            (start (save-excursion (forward-line (- drover-claude-code-ide--dialog-lines)) (point))))
        (cond
         ((save-excursion (re-search-backward drover-claude-code-ide--effort-asks-regexp start t))
          (goto-char (match-end 0))
          (cons 'asks (and (re-search-forward (concat drover-claude-code-ide--yes-regexp "\\([a-z]+\\)") nil t)
                           (match-string-no-properties 1))))
         ((re-search-backward "Set[ \t\n]+effort[ \t\n]+level[ \t\n]+to[ \t\n]+\\([a-z]+\\)" start t)
          (cons 'set (match-string-no-properties 1))))))))

(defun drover-claude-code-ide--switch-effort (buffer effort next else)
  "Switch the session of terminal BUFFER to EFFORT, a string, then call NEXT once.
Typing \"/effort EFFORT\" would save it as the default of new sessions:
/effort alone shows a slider (see
`drover-claude-code-ide--effort-slider'), moved with the arrow keys, a
press at a time once its mark followed the one before, then given the
key that sets the effort for this session only.  A question about the
cache lost, asked for the effort chosen, is answered yes.  ELSE gets a
message instead when the slider does not offer EFFORT, or Claude Code
does not follow (see `drover-claude-code-ide--follow-command')."
  (let ((name (buffer-name buffer))
        (pressed nil)
        (chosen nil))
    (cl-labels
        ((follow (slider press finish late)
           (let* ((levels (plist-get slider :levels))
                  (order (or levels (mapcar #'symbol-name drover-claude-code-effort-levels)))
                  (at (plist-get slider :at)))
             (cond
              ((and levels (not (member effort levels)))
               (funcall finish "%s offers no effort %s, only %s" name effort (string-join levels ", ")))
              ((or chosen (equal at pressed))
               (when late
                 (funcall finish "%s kept its effort slider at %s instead of setting %s" name at effort)))
              ((equal at effort)
               (setq chosen t)
               (funcall press (if (eq (plist-get slider :key) 's) "s" 'return)))
              (t
               (setq pressed at)
               (funcall press (if (< (or (seq-position order at) 0) (or (seq-position order effort) 0))
                                  'right
                                'left))))))
         (look (press finish late)
           (let ((slider (drover-claude-code-ide--effort-slider buffer))
                 (told (and chosen (drover-claude-code-ide--effort-told buffer))))
             (cond
              (slider (follow slider press finish late))
              ((equal told (cons 'set effort)) (funcall finish))
              ((and (equal told (cons 'asks effort)) (not (eq chosen 'answered)))
               (setq chosen 'answered)
               (funcall press 'return))
              ((not late))
              ((eq (car told) 'asks) (funcall finish "%s still asks whether to change its effort" name))
              (chosen (funcall finish "%s did not say it set effort %s" name effort))
              (t (funcall finish "%s showed no effort slider after /effort" name)))))
         (shown ()
           (or (drover-claude-code-ide--effort-slider buffer)
               (let ((told (drover-claude-code-ide--effort-told buffer)))
                 (and (eq (car told) 'asks) told)))))
      (drover-claude-code-ide--follow-command
       buffer "/effort" #'look #'shown
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq-local drover-claude-code-ide--effort (intern effort))))
         (funcall next))
       else))))

;;;; Models of a running session

(defun drover-claude-code-ide--model-picker (buffer)
  "Return what the model picker terminal BUFFER shows tells, or nil without one.
Claude Code shows it for /model: the models numbered, a mark before one,
\"More models\" before those it folds, then the keys it takes.  It shows
those the terminal has room for, the others once the mark comes near.
The value is a plist: :rows, the rows shown, in order, each (NUMBER
. NAME), or (more) for the one folding others; :at, the NUMBER marked,
or `more', nil when none is; :key, a string, the key switching this
session alone to the model marked, `return' when the row marked unfolds
more models, or nil (see `drover-claude-code-ide--picker-key-regexp')."
  (drover-claude-code-ide--render buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (let* ((case-fold-search nil)
             (start (save-excursion (forward-line (- drover-claude-code-ide--dialog-lines)) (point)))
             (end (and (re-search-backward "\\_<esc[ \t\n]+to[ \t\n]+cancel" start t) (point))))
        (when (and end
                   (re-search-backward
                    "^[ \t]*Select model[ \t]*$"
                    (save-excursion (forward-line (- drover-claude-code-ide--picker-lines)) (point)) t))
          (let ((rows nil)
                (at nil))
            (while (re-search-forward drover-claude-code-ide--picker-row-regexp end t)
              (let ((number (if (match-beginning 2) (match-string-no-properties 2) 'more))
                    (name (match-string-no-properties 3)))
                (when (match-beginning 1)
                  (setq at number))
                ;; The model the session runs has a check mark after its name.
                (push (cons number (and name (replace-regexp-in-string " [^[:alnum:])]+\\'" "" name)))
                      rows)))
            (when rows
              (list :rows (nreverse rows) :at at
                    :key (when (re-search-forward drover-claude-code-ide--picker-key-regexp end t)
                           (or (match-string-no-properties 1) 'return))))))))))

(defun drover-claude-code-ide--model-told (buffer model)
  "Return what terminal BUFFER last told of switching to MODEL, a name, or nil.
It is `set' once Claude Code said it switched to MODEL for this session
only; `asks' while it asks whether to, as the conversation is cached for
the model it runs, with the answer yes selected; `asks-other' while it
asks anything else, such as what a PreModelSwitch hook has it ask."
  (drover-claude-code-ide--render buffer)
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (let ((case-fold-search nil)
            (start (save-excursion (forward-line (- drover-claude-code-ide--dialog-lines)) (point)))
            (named (mapconcat #'regexp-quote (split-string model) "[ \t\n]+")))
        (cond
         ((save-excursion (re-search-backward "^[ \t]*Switch model\\?[ \t]*$" start t))
          (goto-char (match-end 0))
          (if (and (save-excursion
                     (re-search-forward "conversation[ \t\n]+is[ \t\n]+cached[ \t\n]+for" nil t))
                   (re-search-forward
                    (concat drover-claude-code-ide--yes-regexp named "[ \t]*$") nil t))
              'asks
            'asks-other))
         ((and (re-search-backward "Set[ \t\n]+model[ \t\n]+to[ \t\n]+" start t)
               (progn (goto-char (match-end 0))
                      (looking-at-p
                       (concat named "[ \t\n]+for[ \t\n]+this[ \t\n]+session[ \t\n]+only"))))
          'set))))))

(defun drover-claude-code-ide--model-name (id)
  "Return the name Claude Code's model picker gives the model ID, or an alias.
A model the catalog its CLI caches does not list goes by its identifier."
  (let* ((catalog (drover-claude-code-catalog))
         (id (drover-claude-code--resolve-model id catalog))
         (base (drover-claude-code--base-id id))
         (entry (drover-claude-code--catalog-model catalog base))
         (window (map-nested-elt entry '(runtime max_input_tokens))))
    (concat (or (alist-get 'name entry) base)
            ;; The suffix changes nothing for a model with such a window anyway.
            (and (string-suffix-p "[1m]" id)
                 (not (and (numberp window) (>= window 1000000)))
                 " (1M context)"))))

(defun drover-claude-code-ide--switch-model (buffer model next else)
  "Switch the session of terminal BUFFER to MODEL, then call NEXT once.
MODEL is its name in Claude Code's picker.  Typing \"/model MODEL\"
would save it as the default of new sessions: /model alone shows the
picker (see `drover-claude-code-ide--model-picker'), where the mark is
moved with the arrow keys, a press at a time once it followed the one
before, and MODEL given the key that switches this session only.  Return
is pressed on the row that unfolds more models alone, as elsewhere it
saves the default.  A question about the cache lost, asked for MODEL, is
answered yes; another, such as a hook's, is not.  ELSE gets a message
instead when the picker does not offer MODEL, or Claude Code does not
follow (see `drover-claude-code-ide--follow-command')."
  (let ((name (buffer-name buffer))
        (pressed nil)
        (visited nil)
        (chosen nil))
    (cl-labels
        ((follow (picker press finish late)
           (let* ((rows (plist-get picker :rows))
                  (at (plist-get picker :at))
                  (key (plist-get picker :key))
                  (target (car (rassoc model rows))))
             (cond
              ((or chosen (null at) (equal (cons at key) pressed)
                   (and (equal at target) (not (stringp key))))
               (when late
                 (funcall finish "%s kept its model picker at %s instead of switching to %s"
                          name (or (alist-get at rows nil nil #'equal) "no model") model)))
              ((equal at target)
               (setq chosen t)
               (funcall press key))
              ((and (not target) (member at visited))
               (funcall finish "%s offers no %s for a running session" name model))
              (t
               (setq pressed (cons at key))
               (funcall press
                        (cond
                         (target (if (< (seq-position rows at #'drover-claude-code-ide--row-p)
                                        (seq-position rows target #'drover-claude-code-ide--row-p))
                                     'down
                                   'up))
                         ((and (eq at 'more) (eq key 'return)) 'return)
                         ;; The mark goes round: back at a row, all were seen.
                         (t (push at visited) 'down)))))))
         (look (press finish late)
           (let ((picker (drover-claude-code-ide--model-picker buffer))
                 (told (and chosen (drover-claude-code-ide--model-told buffer model))))
             (cond
              (picker (follow picker press finish late))
              ((eq told 'set) (funcall finish))
              ((and (eq told 'asks) (not (eq chosen 'answered)))
               (setq chosen 'answered)
               (funcall press 'return))
              ((not late))
              ((memq told '(asks asks-other))
               (funcall finish "%s still asks whether to switch to %s" name model))
              (chosen (funcall finish "%s did not say it switched to %s" name model))
              (t (funcall finish "%s showed no model picker after /model" name)))))
         (shown ()
           (or (drover-claude-code-ide--model-picker buffer)
               (car (memq (drover-claude-code-ide--model-told buffer model) '(asks asks-other))))))
      (drover-claude-code-ide--follow-command
       buffer "/model" #'look #'shown
       (lambda ()
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (setq-local drover-claude-code-ide--effort 'unknown)))
         (funcall next))
       else))))

(defun drover-claude-code-ide--row-p (row number)
  "Return non-nil when ROW of the model picker has NUMBER."
  (equal (car row) number))

;;;; Commands showing a dialog

(defun drover-claude-code-ide--command-blocker (buffer name command)
  "Return why COMMAND cannot be typed in terminal BUFFER, named NAME, or nil.
It would be typed after a draft in the input box."
  (let* ((box (and buffer (drover-claude-code-ide--input-box buffer)))
         (blocker (and (plist-get box :cursor) (drover-claude-code-ide--box-blocker box))))
    (cond
     (blocker (format "%s is not ready for %s: %s" name command blocker))
     ((not (and buffer (drover-claude-code-ide--takes-input-p buffer)))
      (format "%s is not ready for %s" name command)))))

(defun drover-claude-code-ide--follow-command (buffer command look shown next else)
  "Type COMMAND in terminal BUFFER, answer what it shows, then call NEXT once.
LOOK reads the terminal every `drover-claude-code-ide--dialog-interval'
seconds.  It is called with PRESS, which presses a key, a symbol, or
types a string; with FINISH, which ends this; and with non-nil once
`drover-claude-code-ide--dialog-timeout' seconds passed since the last
key.  FINISH called with a format string and its arguments ends it as a
failure: ELSE gets the message instead of NEXT being called, and what
SHOWN, called without argument, then finds showing is closed (see
`drover-claude-code-ide--close-dialog').  Prompts wait meanwhile."
  (let ((name (buffer-name buffer))
        (deadline nil)
        (timer nil)
        (finished nil))
    (cl-labels
        ((finish (&optional format-string &rest arguments)
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq-local drover-claude-code-ide--submitting nil)))
             (if format-string
                 (progn
                   (drover-claude-code-ide--close-dialog buffer shown)
                   (funcall else (apply #'drover-format-message format-string arguments)))
               (condition-case err
                   (funcall next)
                 (error (drover-warn "Could not send the prompt after %s: %s; it is in the kill ring"
                                     command (drover-error-message err)))))))
         (press (key)
           (setq deadline (+ (float-time) drover-claude-code-ide--dialog-timeout))
           (with-current-buffer buffer
             (if (stringp key) (drover-claude-code-ide--type key) (drover-claude-code-ide--press key))))
         (guarded (function)
           (if (not (buffer-live-p buffer))
               (finish "%s is gone" name)
             (condition-case err
                 (funcall function)
               (error
                (if finished
                    (signal (car err) (cdr err))
                  (finish "%s failed in %s: %s" command name (drover-error-message err))))))))
      (with-current-buffer buffer
        ;; Else what COMMAND shows would be closed for the one before it.
        (when drover-claude-code-ide--closing
          (cancel-timer drover-claude-code-ide--closing))
        ;; The prompt must not reach the interface before it switched.
        (setq-local drover-claude-code-ide--submitting t))
      (guarded (lambda ()
                 (press command)
                 (press 'return)
                 (setq timer (run-at-time
                              drover-claude-code-ide--dialog-interval drover-claude-code-ide--dialog-interval
                              (lambda ()
                                (drover-with-reporting "Claude terminal command"
                                  (unless finished
                                    (guarded (lambda ()
                                               (funcall look #'press #'finish
                                                        (> (float-time) deadline))))))))))))))

(defun drover-claude-code-ide--close-dialog (buffer shown)
  "Press Escape in terminal BUFFER on the dialog given up, should one show.
SHOWN, called without argument, returns what shows, nil for nothing.
Left open, a dialog would take the keys of the next prompt.  One not
showing yet is waited for as long again as it was; after Escape, one
under it is.  Escape is pressed once on each: twice in the input box, it
does something else."
  (let ((deadline (+ (float-time) drover-claude-code-ide--dialog-timeout))
        (closed nil)
        (timer nil))
    (cl-flet ((look ()
                (let ((showing (and (buffer-live-p buffer) (funcall shown))))
                  (when (or (not (buffer-live-p buffer)) (> (float-time) deadline))
                    (when timer (cancel-timer timer)))
                  (when (and showing (not (equal showing closed)))
                    (setq closed showing
                          deadline (+ (float-time) drover-claude-code-ide--dialog-close-time))
                    (with-current-buffer buffer
                      (drover-claude-code-ide--press 'escape))))))
      (when (buffer-live-p buffer)
        (setq timer (run-at-time
                     drover-claude-code-ide--dialog-interval drover-claude-code-ide--dialog-interval
                     (lambda () (drover-with-reporting "Claude terminal command" (look)))))
        (with-current-buffer buffer
          (setq-local drover-claude-code-ide--closing timer))
        (drover-with-reporting "Claude terminal command" (look))))))

;;;; Options of a running session

(defun drover-claude-code-ide--apply-options (session options then &optional else)
  "Apply explicit OPTIONS to the running SESSION, then call THEN once.
An agent `drover-claude-code-agent-modes' runs as a permission mode
switches the session to that mode with Shift+Tab (see
`drover-claude-code-ide--switch-mode'), then a model is chosen in the
picker of /model (see `drover-claude-code-ide--switch-model'), then an
effort on the slider of /effort (see
`drover-claude-code-ide--switch-effort'), each once the interface reads
input.  Any other agent, which Claude Code takes at start only, is
reported instead.  ELSE, when given, gets why an option does not apply
instead of THEN being called."
  (let* ((buffer (drover-claude-code-ide--buffer session))
         (name (if buffer (buffer-name buffer) (drover-session-display-title session)))
         (agent (plist-get options :agent))
         (model (plist-get options :model))
         (variant (plist-get options :variant))
         (mode (and agent (drover-claude-code-agent-mode agent))))
    (if (and else agent (not mode))
        (funcall else (format "%s takes agent %s at session start" name agent))
      (when (and agent (not mode))
        (drover-warn "%s takes its agent at session start; keeping its current agent instead of %s"
                     name agent))
      (drover-claude-code-ide--mode-step
       buffer name mode
       (lambda ()
         (drover-claude-code-ide--model-step
          buffer name model
          (lambda ()
            (if (and variant (or model (not (drover-claude-code-ide--runs-effort-p session variant))))
                (drover-claude-code-ide--effort-step buffer name model variant then else)
              (funcall then)))
          else))
       else))))

(defun drover-claude-code-ide--runs-effort-p (session variant)
  "Return non-nil when SESSION is known to run at the effort VARIANT.
Its newest turn ran at it, and drover set no other since: a transcript
tells an effort set from the next answer only."
  (let* ((buffer (drover-claude-code-ide--buffer session))
         (set (and buffer (buffer-local-value 'drover-claude-code-ide--effort buffer))))
    (and (eq variant (plist-get (drover-claude-code-ide--options session) :variant))
         (memq set (list nil variant))
         t)))

(defun drover-claude-code-ide--effort-step (buffer name model variant next &optional else)
  "Switch terminal BUFFER, named NAME, to the effort of VARIANT, then call NEXT.
MODEL, when known, tells the effort VARIANT stands for.  An effort
Claude Code has not, a terminal that cannot take /effort, or a switch
that failed calls ELSE with why; without ELSE, it is reported and NEXT
runs."
  (let* ((else (or else (lambda (message)
                          (drover-warn "%s; keeping its current effort" message)
                          (funcall next))))
         (levels (mapcar #'symbol-name drover-claude-code-effort-levels))
         (effort (seq-find (lambda (candidate) (member candidate levels))
                           (drover-model-effort-candidates model variant)))
         (blocker (drover-claude-code-ide--command-blocker buffer name "/effort")))
    (cond
     ((not effort) (funcall else (format "Claude Code has no effort %s" variant)))
     (blocker (funcall else blocker))
     (t (drover-claude-code-ide--switch-effort buffer effort next else)))))

(defun drover-claude-code-ide--mode-step (buffer name mode next &optional else)
  "Switch terminal BUFFER, named NAME, to permission MODE, then call NEXT once.
Without MODE, NEXT is called at once; a terminal not reading input
keeps its mode, which is reported, or passed to ELSE when given."
  (cond
   ((null mode) (funcall next))
   ((not (and buffer (drover-claude-code-ide--takes-input-p buffer)))
    (if else (funcall else (format "%s is not ready for Shift+Tab" name))
      (drover-warn "%s is not ready for Shift+Tab; keeping its current mode" name)
      (funcall next)))
   (t (drover-claude-code-ide--switch-mode buffer mode next else))))

(defun drover-claude-code-ide--model-step (buffer name model next &optional else)
  "Switch terminal BUFFER, named NAME, to MODEL, then call NEXT.
Without MODEL, NEXT is called at once.  A model Claude Code cannot run,
a terminal that cannot take /model, or a switch that failed calls ELSE
with why; without ELSE, it is reported and NEXT runs."
  (if (null model)
      (funcall next)
    (let ((else (or else (lambda (message)
                           (drover-warn "%s; keeping its current model" message)
                           (funcall next))))
          (id (drover-model-id-for model 'claude-code 'claude-code-ide))
          (blocker (drover-claude-code-ide--command-blocker buffer name "/model")))
      (cond
       ((not id) (funcall else (format "%s cannot run %s" name (drover-model-label model))))
       (blocker (funcall else blocker))
       (t (drover-claude-code-ide--switch-model
           buffer (drover-claude-code-ide--model-name id) next else))))))

(defun drover-claude-code-ide--options (session)
  "Return what SESSION runs, as (:model MODEL :variant VARIANT), or nil.
It is what the newest turn of its transcript ran: a model or an effort
changed since shows from the next answer."
  (drover-with-reporting "Claude Code options"
    (when-let* ((buffer (drover-claude-code-ide--buffer session))
                (id (drover-claude-code-ide-current-session-id buffer))
                (file (drover-claude-code-transcript id (drover-session-directory session)))
                ((file-readable-p file))
                (turn (drover-claude-code-last-turn file))
                ((car turn)))
      (list :model (drover-claude-code-model (car turn) nil (drover-claude-code-catalog))
            :variant (cdr turn)))))

(defun drover-claude-code-ide--settable (_session)
  "Return what a running session can change: its agent, model and effort.
Its agent only among those `drover-claude-code-agent-modes' runs as
permission modes, which Shift+Tab switches."
  '(:agent :model :variant))

;;;; Models

(defun drover-claude-code-ide--models (_directory)
  "Return the models of the catalog Claude Code caches, while a session runs.
The CLI keeps its catalog of models on disk and fetches it again once
stale (see `drover-claude-code-catalog'): it is what a running session
offers, effort levels included.  Nil without a live session, or before
the CLI cached a catalog.  Default variants leave out the settings of
directories, as one list stands for every directory."
  (when (drover-claude-code-ide--buffers)
    (drover-claude-code-catalog-models (drover-claude-code-catalog))))

;;;; Starting sessions

(defun drover-claude-code-ide-start (directory &optional flags)
  "Start a Claude Code session in DIRECTORY, and return its terminal buffer.
FLAGS is a string of command line flags, by default
`claude-code-ide-cli-extra-flags'; unless they resume, continue or name
a session already, \"--session-id UUID\" is added, and the buffer's
`drover-claude-code-ide-session-id' set to UUID.  It starts a new
instance even where a session runs."
  (let* ((flags (string-trim (or flags claude-code-ide-cli-extra-flags "")))
         (id (unless (string-match-p drover-claude-code-ide--session-flags-regexp flags)
               (drover-claude-code-ide--uuid)))
         (default-directory (file-name-as-directory (expand-file-name directory)))
         (current-prefix-arg nil)
         (claude-code-ide-cli-extra-flags
          (if id (string-trim (concat flags " --session-id " id)) flags))
         (before (claude-code-ide-mcp--active-sessions)))
    (claude-code-ide--start-session)
    (when-let* ((mcp-session (seq-find (lambda (candidate) (not (memq candidate before)))
                                       (claude-code-ide-mcp--active-sessions)))
                (buffer (claude-code-ide-mcp-session-buffer mcp-session))
                ((buffer-live-p buffer)))
      (when id
        (with-current-buffer buffer
          (setq-local drover-claude-code-ide-session-id id)))
      buffer)))

(defun drover-claude-code-ide-resume (session-id directory)
  "Resume Claude Code session SESSION-ID in DIRECTORY, and return its terminal.
The CLI finds a conversation among those of the directory it starts in,
so it starts in DIRECTORY itself, as the conversation's project, though
claude-code-ide would start in the root of a project around it.  See
`drover-claude-code-ide-start'."
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (project-find-functions (list (lambda (_directory) (cons 'transient directory)))))
    (when-let* ((buffer (drover-claude-code-ide-start
                         directory
                         (concat (or claude-code-ide-cli-extra-flags "")
                                 " --resume " (shell-quote-argument session-id)))))
      (with-current-buffer buffer
        (setq-local drover-claude-code-ide-session-id session-id))
      buffer)))

(defun drover-claude-code-ide--start-flags (options base)
  "Return the command line flags a new session started with OPTIONS takes.
OPTIONS is a start-options plist; BASE the flags it starts from.  An
agent of `drover-claude-code-agent-modes' becomes its
--permission-mode, another one --agent; :title becomes --name, the
model --model; the variant's effort, when Claude Code has that level,
comes last as --effort, so that it wins over one in BASE."
  (let* ((agent (plist-get options :agent))
         (mode (and agent (drover-claude-code-agent-mode agent)))
         (title (plist-get options :title))
         (model (plist-get options :model))
         (model-id (and model (drover-model-id-for model 'claude-code 'claude-code-ide)))
         (variant (plist-get options :variant))
         (levels (mapcar #'symbol-name drover-claude-code-effort-levels))
         (effort (seq-find (lambda (candidate) (member candidate levels))
                           (drover-model-effort-candidates model variant)))
         (flags (or base "")))
    (cl-flet ((prepend (flag value)
                (setq flags (string-trim (concat flag " " value " " flags)))))
      (cond (mode (prepend "--permission-mode" mode))
            ((and agent (not (string-empty-p agent)))
             (prepend "--agent" (shell-quote-argument agent))))
      (when (and title (not (string-empty-p title)))
        (prepend "--name" (shell-quote-argument title)))
      ;; Aliases carry brackets, such as "opus[1m]": a shell other than
      ;; Bash refuses an unmatched glob.
      (when (and model-id (not (string-empty-p model-id)))
        (prepend "--model" (shell-quote-argument model-id))))
    (if effort
        (string-trim (concat flags " --effort " effort))
      flags)))

(defun drover-claude-code-ide--create (directory engine options then else)
  "Start a session of ENGINE in DIRECTORY with start OPTIONS, and display it.
THEN gets its `drover-session'; ELSE a message, when ENGINE is not
Claude Code or no terminal starts."
  (if (not (eq engine 'claude-code))
      (funcall else (format "claude-code-ide runs Claude Code, not %s" engine))
    (let (buffer failure)
      (condition-case err
          (setq buffer (drover-claude-code-ide-start
                        directory (drover-claude-code-ide--start-flags
                                   options claude-code-ide-cli-extra-flags)))
        (error (setq failure (drover-error-message err))))
      (cond (failure (funcall else failure))
            ((buffer-live-p buffer) (funcall then (drover-claude-code-ide--session-of buffer)))
            (t (funcall else "Could not locate new Claude Code buffer"))))))

;;;; Actions

(defun drover-claude-code-ide--open (session other-window)
  "Display SESSION's terminal, in another window when OTHER-WINDOW is non-nil."
  (let ((buffer (drover-claude-code-ide--live-buffer session)))
    ;; The most recently used session is the one claude-code-ide picks.
    (when-let* ((mcp-session (drover-claude-code-ide--mcp-session buffer)))
      (claude-code-ide--touch-session mcp-session))
    (if other-window
        (pop-to-buffer buffer t)
      (pop-to-buffer-same-window buffer))))

(defun drover-claude-code-ide--respond (session)
  "Display SESSION's terminal, where its request waits for an answer."
  (drover-claude-code-ide--open session nil))

(defun drover-claude-code-ide--interrupt (session)
  "Stop the running turn of SESSION, pressing escape in its terminal."
  (with-current-buffer (drover-claude-code-ide--live-buffer session)
    (drover-claude-code-ide--press 'escape)))

(defun drover-claude-code-ide--mark-seen (session)
  "Mark the ended turn of SESSION seen."
  (drover-claude-code-ide--see (drover-claude-code-ide--live-buffer session)))

(defun drover-claude-code-ide--preview (session callback)
  "Call CALLBACK with the last lines of SESSION's terminal, or nil."
  (funcall callback
           (when-let* ((buffer (drover-claude-code-ide--buffer session)))
             (drover-claude-code-ide--render buffer)
             (with-current-buffer buffer
               (save-excursion
                 (goto-char (point-max))
                 (skip-chars-backward " \t\n")
                 (let ((end (point)))
                   (forward-line (- 1 drover-claude-code-ide--preview-lines))
                   (let ((text (buffer-substring-no-properties (line-beginning-position) end)))
                     (and (not (string-blank-p text)) text))))))))

(defun drover-claude-code-ide--recap (session callback)
  "Call CALLBACK with a recap of the last turn of SESSION.
It is read from the end of the session's transcript (see
`drover-claude-code-recap'), local and short, so at once; a session
whose terminal is gone, as one archived may be, by its conversation.
The backend's :recap."
  (funcall callback
           (or (drover-with-reporting "Claude Code recap"
                 (when-let* ((id (if-let* ((buffer (drover-claude-code-ide--buffer session)))
                                     (drover-claude-code-ide-current-session-id buffer)
                                   (drover-session-engine-id session)))
                             (file (drover-claude-code-transcript id (drover-session-directory session)))
                             ((file-readable-p file)))
                   (drover-claude-code-recap file)))
               (list :failure "No transcript of this session yet"))))

(defun drover-claude-code-ide--close (buffer)
  "Kill terminal BUFFER, and the Claude Code it runs, without asking.
Deleting and archiving close terminals so.  claude-code-ide cleans its
session up as the buffer goes, as when it stops a session itself.  An
archived session's conversation stays, which the CLI recorded as it
went."
  (drover-kill-buffer buffer))

(defun drover-claude-code-ide--close-session (session)
  "Close the terminal of SESSION without asking, as archiving does.
Drover calls it once no turn runs, as closing ends the turn.  What its
input box holds unsent goes to the kill ring first (see
`drover-claude-code-ide-unsent-input'); the value is non-nil when
there was some.  The backend's :close."
  (when-let* ((buffer (drover-claude-code-ide--buffer session)))
    (prog1 (drover-keep-unsent
            (list (drover-with-reporting "reading the input of a Claude terminal"
                    (drover-claude-code-ide-unsent-input buffer)))
            buffer)
      (drover-claude-code-ide--close buffer))))

(defun drover-claude-code-ide--delete (session)
  "Delete SESSION for good: close its terminal, then delete its conversation.
The conversation's files are those Claude Code's SDK deletes (see
`drover-claude-code-session-files'), found before the terminal is
closed, so that a session whose transcript is not found keeps its
terminal; the terminal is closed first, as a running CLI would write
its transcript anew.  The backend's :delete."
  (let* ((buffer (drover-claude-code-ide--buffer session))
         (files (drover-claude-code-session-files (drover-session-engine-id session)
                                                  (drover-session-directory session))))
    (when (buffer-live-p buffer)
      (drover-claude-code-ide--close buffer))
    (drover-claude-code-delete-session-files files)
    (drover-backend-changed 'claude-code-ide)))

(defun drover-claude-code-ide-fork (session-id directory)
  "Start a Claude Code session forking session SESSION-ID, of DIRECTORY.
Return its terminal buffer.  It resumes SESSION-ID under a new
identifier, as \=`--fork-session' does, which it is given at start, so
that the buffer's `drover-claude-code-ide-session-id' names the fork
at once.  See `drover-claude-code-ide-start'."
  (let ((fork (drover-claude-code-ide--uuid)))
    (when-let* ((buffer (drover-claude-code-ide-start
                         directory
                         (concat (or claude-code-ide-cli-extra-flags "")
                                 " --resume " (shell-quote-argument session-id)
                                 " --fork-session --session-id " fork))))
      (with-current-buffer buffer
        (setq-local drover-claude-code-ide-session-id fork))
      buffer)))

(defun drover-claude-code-ide--fork (session)
  "Fork SESSION whole into a new session, in a terminal of its own.
The backend's :fork."
  (or (drover-claude-code-ide-fork (drover-session-engine-id session)
                                   (drover-session-directory session))
      (user-error "Could not locate the new Claude Code buffer")))

(defun drover-claude-code-ide-fork-hidden (session-id directory then else)
  "Fork session SESSION-ID, of DIRECTORY, into a terminal shown in no window.
As `drover-claude-code-ide-fork' forks it.  THEN gets the fork's
`drover-session', which knows its conversation at once, ELSE a message
when no terminal starts."
  (let (buffer failure)
    (condition-case err
        (save-window-excursion
          (let ((display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t))))
            (setq buffer (drover-claude-code-ide-fork session-id directory))))
      (error (setq failure (drover-error-message err))))
    (cond (failure (funcall else failure))
          ((buffer-live-p buffer) (funcall then (drover-claude-code-ide--session-of buffer)))
          (t (funcall else "Could not locate the new Claude Code buffer")))))

(defun drover-claude-code-ide--fork-hidden (session then else)
  "Fork SESSION whole into a terminal of its own, shown in no window.
THEN gets the fork's session, ELSE a message.  The backend's
:fork-hidden."
  (drover-claude-code-ide-fork-hidden (drover-session-engine-id session)
                                      (drover-session-directory session)
                                      then else))

(defun drover-claude-code-ide--compact (session)
  "Compact the conversation of SESSION, typing /compact in its terminal.
Only once its turn ended, as far as its status tells, and its interface
reads input, as when switching models.  The backend's :compact."
  (let ((buffer (drover-claude-code-ide--live-buffer session))
        (title (drover-session-display-title session)))
    (when (drover-session-turn-active-p session)
      (user-error "%s is in the middle of a turn; compact it once the turn ends" title))
    (unless (drover-claude-code-ide--takes-input-p buffer)
      (user-error "%s does not read input yet" title))
    (with-current-buffer buffer
      (drover-claude-code-ide--type "/compact")
      (drover-claude-code-ide--press 'return))))

(defun drover-claude-code-ide--fit-width (session columns)
  "Give the terminal of SESSION COLUMNS columns, kept whatever its windows.
Claude Code repaints the conversation at that width.  The backend's
:fit-width."
  (with-current-buffer (drover-claude-code-ide--live-buffer session)
    (claude-code-ide-reflow-set-width columns)))

(defconst drover-claude-code-ide--terminal-operations
  '(:open :respond :dismiss :interrupt :mark-seen :preview :rename :compact)
  "Operations that need the session's terminal.")

(defun drover-claude-code-ide--supports (session operation)
  "Return non-nil when OPERATION applies to SESSION.
Those of `drover-claude-code-ide--terminal-operations' need its live
terminal, which a session archived may have lost, compacting and
renaming a turn over too, as slash commands typed; fitting its width
needs a terminal that repaints at a new one; forking and deleting
need its conversation, which a terminal not started by drover tells
once Claude Code recorded it.  The backend's :supports."
  (cond ((and (memq operation '(:compact :rename)) (drover-session-turn-active-p session))
         ;; Typed as slash commands, they wait for the turn to end.
         nil)
        ((eq operation :fit-width)
         ;; Only a terminal that repaints keeps a width of its own.
         (when-let* (((fboundp 'claude-code-ide-reflow-set-width))
                     (buffer (drover-claude-code-ide--buffer session)))
           (and (with-current-buffer buffer (bound-and-true-p claude-code-ide-reflow-mode)) t)))
        ((memq operation drover-claude-code-ide--terminal-operations)
         (and (drover-claude-code-ide--buffer session) t))
        ((memq operation '(:fork :fork-hidden :delete))
         (and (drover-session-engine-id session) (drover-session-directory session) t))
        (t t)))

(defun drover-claude-code-ide--new (directory)
  "Start a Claude Code session in DIRECTORY, and display it."
  (or (drover-claude-code-ide-start directory)
      (user-error "Could not locate new Claude Code buffer")))

(defun drover-claude-code-ide--rename (session title)
  "Rename SESSION to TITLE, typing /rename in its terminal.
Claude Code records TITLE as the title the user gave, which its desktop
app and its /resume picker show, and drover lists the session under;
the terminal's buffer follows (see
`drover-name-buffers-after-titles').  Only once its turn ended,
as far as its status tells, and its input box is empty, as for a
prompt: what is typed would join a draft.  TITLE goes on one line.  The
backend's :rename."
  (let ((buffer (drover-claude-code-ide--live-buffer session))
        (name (drover-session-display-title session))
        (title (string-trim (replace-regexp-in-string "[ \t\n\r\f\v]+" " " title))))
    (when (string-empty-p title)
      (user-error "A session needs a title"))
    (when (drover-session-turn-active-p session)
      (user-error "%s is in the middle of a turn; rename it once the turn ends" name))
    (when-let* ((blocker (drover-claude-code-ide--blocker session)))
      (user-error "%s cannot take /rename now: %s" name blocker))
    (with-current-buffer buffer
      (drover-claude-code-ide--type (concat "/rename " title))
      (drover-claude-code-ide--press 'return))
    (when-let* ((id (drover-claude-code-ide-live-session-id buffer)))
      (drover-claude-code-ide--later buffer drover-claude-code-ide--rename-delay
                                     (lambda () (drover-claude-code-transcripts-check id))))))

(defun drover-claude-code-ide--buffer-name (title)
  "Return the name of a terminal of TITLE.
As `drover-claude-code-ide-rename-format' says.  The backend's
:buffer-name."
  (format drover-claude-code-ide-rename-format title))

(defun drover-claude-code-ide--name-buffer (buffer name)
  "Name terminal BUFFER NAME, made unique.
The terminal's title no longer renames it.  The backend's
:name-buffer."
  (with-current-buffer buffer
    (rename-buffer name t)
    (cond ((derived-mode-p 'ghostel-mode) (setq-local ghostel-buffer-name-function nil))
          ((derived-mode-p 'vterm-mode) (setq-local vterm-buffer-name-string nil)))))

(defun drover-claude-code-ide--default-buffer-name-p (buffer)
  "Return non-nil while terminal BUFFER has a Claude terminal's name.
See `drover-claude-code-ide-buffer-regexp'.  The backend's
:default-buffer-name-p."
  (string-match-p drover-claude-code-ide-buffer-regexp (buffer-name buffer)))

(defun drover-claude-code-ide-buffer-for-directory (dir)
  "Return the live terminal of a Claude Code session for DIR, or nil.
With several, the most recently used."
  (when-let* ((mcp-session (claude-code-ide-mcp--mru-session dir)))
    (drover-claude-code-ide--live-p mcp-session)))

;;;; The engine's front end

(defun drover-claude-code-ide--cli-flags ()
  "Return the flags claude-code-ide starts Claude Code with."
  claude-code-ide-cli-extra-flags)

(defun drover-claude-code-ide--working-directory (directory)
  "Return the directory claude-code-ide starts a session for DIRECTORY in."
  (let ((default-directory (file-name-as-directory (expand-file-name directory))))
    (claude-code-ide--get-working-directory)))

;;;; Installing

(defun drover-claude-code-ide--register ()
  "Register the `claude-code-ide' backend, and its live model source."
  (drover-register-backend
   'claude-code-ide
   :label "Claude Code IDE"
   ;; From the transcripts, see `drover-recorded-run'.
   :caches t
   :sessions #'drover-claude-code-ide--sessions
   :session #'drover-claude-code-ide--session
   :open #'drover-claude-code-ide--open
   :respond #'drover-claude-code-ide--respond
   :interrupt #'drover-claude-code-ide--interrupt
   :mark-seen #'drover-claude-code-ide--mark-seen
   :preview #'drover-claude-code-ide--preview
   :recap #'drover-claude-code-ide--recap
   :new #'drover-claude-code-ide--new
   :buffer #'drover-claude-code-ide--buffer
   :close #'drover-claude-code-ide--close-session
   :runs-in-buffer t
   :rename #'drover-claude-code-ide--rename
   :buffer-name #'drover-claude-code-ide--buffer-name
   :name-buffer #'drover-claude-code-ide--name-buffer
   :default-buffer-name-p #'drover-claude-code-ide--default-buffer-name-p
   :delete #'drover-claude-code-ide--delete
   :fork #'drover-claude-code-ide--fork
   :fork-hidden #'drover-claude-code-ide--fork-hidden
   :compact #'drover-claude-code-ide--compact
   :fit-width #'drover-claude-code-ide--fit-width
   :supports #'drover-claude-code-ide--supports
   :engines '(claude-code)
   :create #'drover-claude-code-ide--create
   :check #'drover-pending-check
   :waits #'drover-pending-waits
   :dismiss #'drover-claude-code-ide--dismiss
   :dismiss-confirms t
   :apply-options #'drover-claude-code-ide--apply-options
   :send #'drover-claude-code-ide--send
   :options #'drover-claude-code-ide--options
   :settable #'drover-claude-code-ide--settable
   :blocker #'drover-claude-code-ide--blocker
   :submit #'drover-claude-code-ide--deliver
   :notice #'drover-claude-code-notice)
  ;; After live agent-shell shells, whose model identifiers their ACP
  ;; agent takes.
  (drover-register-model-source 'claude-code #'drover-claude-code-ide--models -5 t))

(defun drover-claude-code-ide--terminal-killed ()
  "Report a Claude terminal going away."
  (drover-with-reporting "Claude terminal"
    (when (or drover-claude-code-ide--token
              (drover-claude-code-ide--claude-buffer-p (current-buffer)))
      (drover-backend-changed 'claude-code-ide))))

(defun drover-claude-code-ide--terminal-exited (&optional buffer event &rest _)
  "Report a terminal BUFFER whose program exited, as the sentinel's EVENT tells.
Its session leaves the live ones.  A CLI that exited with an error
crashed: its conversation shows failed until seen (see
`drover-agent-crashed'), claude-code-ide killing the terminal; one the
user quit is no crash."
  (drover-with-reporting "Claude terminal"
    (when-let* (((stringp event))
                ((string-match "exited abnormally with code \\([0-9]+\\)" event))
                (code (match-string 1 event))
                ((buffer-live-p buffer))
                (id (ignore-errors (drover-claude-code-ide-live-session-id buffer))))
      (drover-agent-crashed 'claude-code id (format "Claude Code exited with code %s" code)))
    (drover-backend-changed 'claude-code-ide)))

(defun drover-claude-code-ide--setup-terminal ()
  "Let the current terminal tell its session, when Claude's, and report it.
RET quotes in drover's prompt there while the terminal is read (see
`drover-claude-code-ide-quote')."
  (drover-with-reporting "Claude terminal"
    (setq-local drover-session-at-point-function #'drover-claude-code-ide--buffer-session)
    (setq-local drover-claude-code-ide--quoting t)
    (add-hook 'kill-buffer-hook #'drover-claude-code-ide--terminal-killed nil t)
    (add-hook 'pre-command-hook #'drover-claude-code-ide--note-key nil t)
    (add-hook 'drover-peer-input-functions #'drover-claude-code-ide--note-peer-input nil t)
    (drover-claude-code-ide--watch-status)
    (drover-backend-changed 'claude-code-ide)))

(defun drover-claude-code-ide--teardown-terminal ()
  "Undo `drover-claude-code-ide--setup-terminal' in the current terminal."
  (when (eq drover-session-at-point-function #'drover-claude-code-ide--buffer-session)
    (kill-local-variable 'drover-session-at-point-function))
  (kill-local-variable 'drover-claude-code-ide--quoting)
  (remove-hook 'kill-buffer-hook #'drover-claude-code-ide--terminal-killed t)
  (remove-hook 'pre-command-hook #'drover-claude-code-ide--note-key t)
  (remove-hook 'drover-peer-input-functions #'drover-claude-code-ide--note-peer-input t))

(defun drover-claude-code-ide--hooks ()
  "Return the hooks the backend follows, as (HOOK . FUNCTION)."
  (append (mapcar (lambda (mode)
                    (cons (intern (format "%s-hook" mode)) #'drover-claude-code-ide--setup-terminal))
                  drover-claude-code-ide-terminal-modes)
          '((ghostel-program-status-functions . drover-claude-code-ide--status-changed)
            (ghostel-exit-functions . drover-claude-code-ide--terminal-exited)
            (vterm-exit-functions . drover-claude-code-ide--terminal-exited))))

(defun drover-claude-code-ide--add-hooks (&rest _)
  "Add the backend to the hooks of the terminals that are defined.
A hook is left alone until its package defines it: adding to a hook
customization option not yet defined would replace its default value."
  (drover-with-reporting "Claude terminal hooks"
    (pcase-dolist (`(,hook . ,function) (drover-claude-code-ide--hooks))
      (when (boundp hook)
        (add-hook hook function)))))

(defun drover-claude-code-ide--remove-hooks ()
  "Remove the backend from the hooks of the terminals."
  (pcase-dolist (`(,hook . ,function) (drover-claude-code-ide--hooks))
    ;; `remove-hook' defines an unbound hook, as `add-hook' does.
    (when (boundp hook)
      (remove-hook hook function))))

(defun drover-claude-code-ide--terminals ()
  "Return the live buffers in a terminal mode."
  (seq-filter #'drover-claude-code-ide--terminal-p (buffer-list)))

(defun drover-claude-code-ide--note-focus (&rest _)
  "Do nothing: drover follows the windows (see `drover--see-looked-at').
An older drover hooked it to window and focus changes; installing the
backend removes it."
  nil)

(defun drover-claude-code-ide--install ()
  "Register the backend and follow terminals, existing and future.
Unless set already, `drover-claude-code-start-flags-function' and
`drover-claude-code-project-directory-function' answer as
claude-code-ide starts sessions."
  (drover-claude-code-ide--register)
  (drover-register-resumer 'claude-code 'claude-code-ide #'drover-claude-code-ide-resume)
  (drover-claude-code-transcripts-install 'claude-code-ide)
  (unless drover-claude-code-start-flags-function
    (setq drover-claude-code-start-flags-function #'drover-claude-code-ide--cli-flags))
  (unless drover-claude-code-project-directory-function
    (setq drover-claude-code-project-directory-function
          #'drover-claude-code-ide--working-directory))
  (advice-add 'claude-code-ide--create-terminal-session :around
              #'drover-claude-code-ide--track-terminal)
  (drover-claude-code-ide--add-hooks)
  (add-to-list 'emulation-mode-map-alists 'drover-claude-code-ide--quote-maps)
  ;; Terminal packages may load later.
  (add-hook 'after-load-functions #'drover-claude-code-ide--add-hooks)
  ;; An older drover followed the windows itself: drover does now.
  (remove-hook 'window-selection-change-functions #'drover-claude-code-ide--note-focus)
  (remove-hook 'window-buffer-change-functions #'drover-claude-code-ide--note-focus)
  (remove-function after-focus-change-function #'drover-claude-code-ide--note-focus)
  (dolist (buffer (drover-claude-code-ide--terminals))
    (with-current-buffer buffer
      (drover-claude-code-ide--setup-terminal))))

(defun drover-claude-code-ide--uninstall ()
  "Undo `drover-claude-code-ide--install'."
  (drover-claude-code-ide--stop-status)
  (drover-unregister-backend 'claude-code-ide)
  (drover-unregister-resumer 'claude-code 'claude-code-ide)
  (drover-claude-code-transcripts-uninstall 'claude-code-ide)
  (drover-unregister-model-source 'claude-code #'drover-claude-code-ide--models)
  (when (eq drover-claude-code-start-flags-function #'drover-claude-code-ide--cli-flags)
    (setq drover-claude-code-start-flags-function nil))
  (when (eq drover-claude-code-project-directory-function
            #'drover-claude-code-ide--working-directory)
    (setq drover-claude-code-project-directory-function nil))
  (advice-remove 'claude-code-ide--create-terminal-session
                 #'drover-claude-code-ide--track-terminal)
  (drover-claude-code-ide--remove-hooks)
  (setq emulation-mode-map-alists (delq 'drover-claude-code-ide--quote-maps emulation-mode-map-alists))
  (remove-hook 'after-load-functions #'drover-claude-code-ide--add-hooks)
  (mapc #'drover-claude-code-ide--stop-watching drover-claude-code-ide--watchers)
  (dolist (buffer (drover-claude-code-ide--terminals))
    (with-current-buffer buffer
      (drover-claude-code-ide--teardown-terminal))))

(defun drover-claude-code-ide--activate ()
  "Load claude-code-ide, register the backend and follow its terminals.
claude-code-ide is loaded here rather than when this file compiles,
which drover does without claude-code-ide.  `drover' loads this file
once claude-code-ide is loaded; an autoloaded function of this file
may load it first, and claude-code-ide with it."
  (require 'claude-code-ide)
  (drover-claude-code-ide--install))

(drover-claude-code-ide--activate)

(defun drover-claude-code-ide-unload-function ()
  "Forget the `claude-code-ide' backend and stop following terminals."
  (drover-claude-code-ide--uninstall)
  nil)

(provide 'drover-claude-code-ide)
;;; drover-claude-code-ide.el ends here
