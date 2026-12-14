;;; drover-items-hook-test.el --- Tests for Claude Code's items hook  -*- lexical-binding: t; -*-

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

;; The hook program showing a list of items in a terminal of Claude
;; Code, etc/drover-items-hook.mjs, run by Node.js as Claude Code runs
;; it after the tool drover-session-items-set: the hook's JSON on its
;; standard input, the tool's response in it.  The table is the one
;; `drover-items-table' renders.  Skipped where node is not found.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'drover-items)
(require 'json)

(defconst drover-items-hook-test-program
  (expand-file-name "../etc/drover-items-hook.mjs"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The hook program tested.")

(defconst drover-items-hook-test-tool "mcp__anvil-tools__drover-session-items-set"
  "The tool as Claude Code names it, after the MCP server of its settings.")

(defun drover-items-hook-test-run (input)
  "Run the hook program on INPUT, its standard input.
INPUT is a string, or an alist written as JSON.  Return (STATUS
. OUTPUT), OUTPUT what it printed, standard error included."
  (let ((file (make-temp-file "drover-items-hook-input")))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region (if (stringp input) input (decode-coding-string (json-serialize input) 'utf-8))
                          nil file nil 'silent))
          (let* ((coding-system-for-read 'utf-8)
                 (status (call-process "node" file t nil drover-items-hook-test-program)))
            (cons status (buffer-string))))
      (delete-file file))))

(defun drover-items-hook-test-table ()
  "Return the table drover renders of a list of four items, as the tools answer it."
  (let ((drover-items-status-icons '((open . "o") (blocked . "x") (done . "v")))
        (drover-items--serving (make-hash-table :test #'equal)))
    (drover-items-table
     (list (list :id 1 :title "Fix the cache key" :status 'open :next "Measure it"
                 :link '("https://example.com/cache" . "the bug"))
           (list :id 2 :title "Vendor | terms" :status 'blocked :next "Ask again")
           (list :id 3 :title "Old fix" :status 'done)
           (list :id 12 :title "Réviser 文書" :status 'open :next "Lire")))))

(defun drover-items-hook-test-answer (&rest more)
  "Return the answer of the tool as JSON text: a list kept, with its table.
MORE are other members, an alist, which come first."
  (decode-coding-string
   (json-serialize `(,@more
                     (outcome . "kept") (key . "claude-code-ide/terminal-1")
                     (title . "Parser work") (show . t) (count . 4)
                     (items . [])
                     (table . ,(drover-items-hook-test-table))))
   'utf-8))

(defun drover-items-hook-test-input (response &rest more)
  "Return the input Claude Code gives the hook after the tool answered RESPONSE.
MORE are other members, as an alist, which replace those of the same name."
  (append more
          (seq-remove (lambda (member) (assq (car member) more))
                      (list (cons 'session_id "0f1e2d3c-aaaa-bbbb-cccc-00000000000a")
                            (cons 'hook_event_name "PostToolUse")
                            (cons 'cwd "/tmp")
                            (cons 'tool_name drover-items-hook-test-tool)
                            (cons 'tool_input (list (cons 'items [])))
                            (cons 'tool_response response)))))

(defun drover-items-hook-test-message (output)
  "Return the lines of the message OUTPUT, what the hook program printed, shows."
  (let ((data (json-parse-string output :object-type 'alist)))
    ;; Shown to the user, and nothing given to the model.
    (should (equal (mapcar #'car data) '(systemMessage)))
    (split-string (alist-get 'systemMessage data) "\n")))

(defconst drover-items-hook-test-lines
  '("drover keeps 4 items for Parser work:"
    ""
    "#   Status     Item                                              Next"
    "--  ---------  ------------------------------------------------  ----"
    "1   o open     [[https://example.com/cache][Fix the cache key]]  Measure it"
    "2   x blocked  Vendor | terms                                    Ask again"
    "3   v done     Old fix"
    "12  o open     Réviser 文書                                      Lire")
  "The message of the list of `drover-items-hook-test-table'.")

(ert-deftest drover-items-hook-test-table-shown ()
  "A list given as a whole shows as a message to the user, its table in aligned plain text."
  (skip-unless (executable-find "node"))
  ;; The response as content blocks, as Claude Code gives an MCP tool's.
  (pcase-let ((`(,status . ,output)
               (drover-items-hook-test-run
                (drover-items-hook-test-input
                 (vector `((type . "text") (text . ,(drover-items-hook-test-answer))))))))
    (should (eql status 0))
    ;; Plain text, as drover wrote it: no figure space between an icon and its word.
    (should-not (string-search (string #x2007) (drover-items-hook-test-table)))
    (should-not (string-search (string #x2007) output))
    (should (equal (drover-items-hook-test-message output) drover-items-hook-test-lines)))
  ;; As text alone, as an object holding the content, and as the answer itself.
  (dolist (response (list (drover-items-hook-test-answer)
                          `((content . ,(vector `((type . "text") (text . ,(drover-items-hook-test-answer))))))
                          (json-parse-string (drover-items-hook-test-answer) :object-type 'alist)))
    (should (equal (drover-items-hook-test-message
                    (cdr (drover-items-hook-test-run (drover-items-hook-test-input response))))
                   drover-items-hook-test-lines)))
  ;; The tool under another server's name; a review, which older text may still pass, changes nothing.
  (dolist (review '(t :false))
    (should (equal (drover-items-hook-test-message
                    (cdr (drover-items-hook-test-run
                          (drover-items-hook-test-input (drover-items-hook-test-answer)
                                                        `(tool_input . ((items . []) (review . ,review)))
                                                        '(tool_name . "mcp__emacs__drover-session-items-set")))))
                   drover-items-hook-test-lines)))
  ;; An answer of an older drover, which tells nothing of showing, shows.
  (should (equal (drover-items-hook-test-message
                  (cdr (drover-items-hook-test-run
                        (drover-items-hook-test-input
                         (let ((answer (json-parse-string (drover-items-hook-test-answer) :object-type 'alist)))
                           (assq-delete-all 'show answer))))))
                 drover-items-hook-test-lines)))

(ert-deftest drover-items-hook-test-taken-status ()
  "The status of an item another session took shows its icon alone, the session's link in Next.
In the table, that icon links to the session, which a terminal follows
not: the link would widen the column of statuses."
  (skip-unless (executable-find "node"))
  (let* ((table (let ((drover-items-status-icons '((open . "o")))
                      (drover-items-destination-icons '((taken . ">")))
                      (drover-items--serving (make-hash-table :test #'equal)))
                  (drover-items-table
                   (list (list :id 1 :title "Port the parser" :status 'open :next "Review it"
                               :session (list :engine 'claude-code :id "abc" :host "core" :title "Parser port"))))))
         (link "[[agent-session://core/claude-code/abc][Parser port]]"))
    ;; The table links the icon to the session.
    (should (string-search "| o open [[agent-session://core/claude-code/abc][>]] |" table))
    (should (equal (drover-items-hook-test-message
                    (cdr (drover-items-hook-test-run
                          (drover-items-hook-test-input
                           (decode-coding-string (json-serialize `((count . 1) (table . ,table))) 'utf-8)))))
                   (list "drover keeps 1 item:"
                         ""
                         "#  Status    Item             Next"
                         "-  --------  ---------------  ----"
                         (concat "1  o open >  Port the parser  " link " (archived) · Review it"))))))

(ert-deftest drover-items-hook-test-nothing-shown ()
  "No table, a call updating some items, a subagent's call, another tool or event: nothing is printed."
  (skip-unless (executable-find "node"))
  (dolist (input (list
                  ;; A refusal, and a job still pending, hold no table.
                  (drover-items-hook-test-input
                   (vector '((type . "text") (text . "Nothing kept: item 1 names no session drover knows"))))
                  (drover-items-hook-test-input "{\"pending\":true,\"job\":\"job-1\"}")
                  ;; A session without a list: its table is null.
                  (drover-items-hook-test-input "{\"outcome\":\"read\",\"count\":0,\"table\":null}")
                  ;; What is no table.
                  (drover-items-hook-test-input "{\"outcome\":\"kept\",\"table\":\"three items\"}")
                  (drover-items-hook-test-input "{\"outcome\":\"kept\",\"table\":\"| alone |\"}")
                  ;; A call that updated some items of a longer list: drover tells not to show it.
                  (drover-items-hook-test-input
                   (let ((answer (json-parse-string (drover-items-hook-test-answer) :object-type 'alist)))
                     (setf (alist-get 'show answer) :false)
                     answer))
                  ;; A subagent's call.
                  (drover-items-hook-test-input (drover-items-hook-test-answer) '(agent_id . "agent-7"))
                  ;; Another tool, another event.
                  (drover-items-hook-test-input (drover-items-hook-test-answer)
                                                '(tool_name . "mcp__anvil-tools__drover-session-items"))
                  (drover-items-hook-test-input (drover-items-hook-test-answer)
                                                '(hook_event_name . "PreToolUse"))
                  ;; No response at all.
                  (drover-items-hook-test-input :null)))
    (should (equal (drover-items-hook-test-run input) '(0 . "")))))

(ert-deftest drover-items-hook-test-malformed-input ()
  "An input that is no JSON, or not the hook's, prints nothing and fails nothing."
  (skip-unless (executable-find "node"))
  (dolist (input '("" "not json" "[1, 2" "null" "42" "\"text\"" "[]"
                   "{\"hook_event_name\":\"PostToolUse\"}"
                   "{\"hook_event_name\":\"PostToolUse\",\"tool_name\":7,\"tool_response\":{\"table\":\"| a |\\n|---|\\n| b |\"}}"
                   "{\"hook_event_name\":\"PostToolUse\",\"tool_name\":\"mcp__anvil-tools__drover-session-items-set\",\"tool_input\":\"x\",\"tool_response\":\"{\\\"table\\\": 7\"}"))
    (should (equal (drover-items-hook-test-run input) '(0 . "")))))

(ert-deftest drover-items-hook-test-long-list ()
  "A long cell overflows its column alone, and a message past its bound is cut at a line."
  (skip-unless (executable-find "node"))
  (let* ((long (make-string 70 ?w))
         (table (concat "| # | Item | Next |\n|---|---|---|\n"
                        (format "| 1 | %s | first |\n" long)
                        "| 2 | short | second |\n"
                        (mapconcat (lambda (index) (format "| %d | %s | n |" index (make-string 60 ?x)))
                                   (number-sequence 3 400) "\n")))
         (lines (drover-items-hook-test-message
                 (cdr (drover-items-hook-test-run
                       (drover-items-hook-test-input
                        (decode-coding-string (json-serialize `((count . 400) (table . ,table))) 'utf-8)))))))
    (should (equal (car lines) "drover keeps 400 items:"))
    ;; The column is padded to 48 columns at most: the long cell overflows, the others align.
    (should (equal (nth 4 lines) (format "1    %s  first" long)))
    (should (equal (nth 5 lines) (concat "2    short" (make-string 45 ?\s) "second")))
    ;; Cut at a line, the last telling how many lines were left out.
    (should (string-match "\\`… \\([0-9]+\\) more lines, left out of this message\\'" (car (last lines))))
    (should (= (+ (length lines) (string-to-number (match-string 1 (car (last lines)))))
               (+ 2 2 400 1)))
    (should (length< (string-join lines "\n") 20100))))

(provide 'drover-items-hook-test)
;;; drover-items-hook-test.el ends here
