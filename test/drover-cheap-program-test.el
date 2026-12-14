;;; drover-cheap-program-test.el --- Tests of the program asking the cheap model  -*- lexical-binding: t; -*-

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

;; The program etc/drover-cheap.mjs, run by Node.js as another program
;; runs it, against a batch Emacs serving over TCP, as Core's Emacs
;; serves, through the real emacsclient: drover-cheap loaded there, its
;; generation stubbed, so that no model is asked.  Skipped where node or
;; emacsclient is not found.  Nothing talks to the user's Emacs.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
(require 'json)
(require 'server)

(defconst drover-cheap-program-test-program
  (expand-file-name "../etc/drover-cheap.mjs"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The program tested.")

(defun drover-cheap-program-test-emacsclient ()
  "Return the emacsclient beside this Emacs, else the first on the path, or nil."
  (or (executable-find (expand-file-name "emacsclient" invocation-directory))
      (executable-find "emacsclient")))

(defun drover-cheap-program-test--server (directory)
  "Start a batch Emacs serving over TCP, its server file in DIRECTORY; return its process.
Its `drover-cheap-generate' answers at once what the prompt names:
\"hang\" never, \"fail\" a failure, anything else its arguments, as
text; each request asked is kept in `test--asked', and each cancelled
in `test--cancelled'."
  (make-process
   :name "drover-cheap-server"
   :buffer (generate-new-buffer " *drover cheap server*")
   :noquery t
   :connection-type 'pipe
   :command (append (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch")
                    (mapcan (lambda (directory) (list "-L" directory)) load-path)
                    (list "--eval"
                          (format "%S"
                                  `(progn
                                     (setq server-use-tcp t
                                           server-host "127.0.0.1"
                                           server-auth-dir ,directory
                                           server-name "cheap")
                                     (require 'drover-cheap)
                                     (defvar test--asked nil)
                                     (defvar test--cancelled 0)
                                     (defun drover-cheap-generate (prompt system callback &rest keys)
                                       (push (list prompt system keys) test--asked)
                                       (cond
                                        ((string-search "hang" prompt))
                                        ((string-search "fail" prompt)
                                         (run-with-timer 0.05 nil callback '(:failure "quota exceeded")))
                                        (t
                                         (run-with-timer 0.05 nil callback
                                                         (list :text (format "%S" (list prompt system keys))
                                                               :model "stub/quick" :name "Stub Quick"))))
                                       (lambda () (setq test--cancelled (1+ test--cancelled))))
                                     (server-start)
                                     (while t (accept-process-output nil 0.5))))))))

(defun drover-cheap-program-test-left ()
  "Return the directories the program made in the temporary directory, as names."
  (directory-files temporary-file-directory nil "\\`drover-cheap-[[:alnum:]_-]\\{6\\}\\'"))

(defun drover-cheap-program-test-run (prompt &rest arguments)
  "Run the program on PROMPT, its standard input, with ARGUMENTS.
Return (STATUS OUTPUT ERRORS), what it printed on its standard output
and its standard error."
  (let ((input (make-temp-file "drover-cheap-input"))
        (errors (make-temp-file "drover-cheap-errors")))
    (unwind-protect
        (with-temp-buffer
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region prompt nil input nil 'silent))
          (let* ((coding-system-for-read 'utf-8)
                 (status (apply #'call-process "node" input (list t errors) nil
                                drover-cheap-program-test-program arguments)))
            (list status (buffer-string)
                  (with-temp-buffer
                    (insert-file-contents errors)
                    (buffer-string)))))
      (delete-file input)
      (delete-file errors))))

(ert-deftest drover-cheap-program-test-round-trip ()
  "A program asks through emacsclient and gets the answer, or why there is none."
  (skip-unless (executable-find "node"))
  (let ((client (drover-cheap-program-test-emacsclient)))
    (skip-unless client)
    (let* ((directory (file-name-as-directory (make-temp-file "drover-cheap-server-" t)))
           (server-file (expand-file-name "cheap" directory))
           (process (drover-cheap-program-test--server directory))
           (deadline (+ (float-time) 30))
           (common (list "--emacsclient" client "--server-file" server-file))
           (left (drover-cheap-program-test-left)))
      (unwind-protect
          (cl-flet ((ask (prompt &rest arguments)
                      (apply #'drover-cheap-program-test-run prompt (append common arguments)))
                    (server (form)
                      (let ((server-auth-dir directory)
                            (server-use-tcp t))
                        (server-eval-at "cheap" form))))
            (while (and (not (file-exists-p server-file)) (< (float-time) deadline) (process-live-p process))
              (accept-process-output process 0.1))
            (should (file-exists-p server-file))
            ;; The answer on the standard output, the request as asked.
            (pcase-let ((`(,status ,output ,errors) (ask "document.title\n" "--system" "Describe it, \"briefly\"."
                                                          "--quick" "--variant" "none" "--variant" "low"
                                                          "--timeout" "7")))
              (should (equal errors ""))
              (should (= status 0))
              (should (equal (car (read-from-string output))
                             '("document.title\n" "Describe it, \"briefly\"."
                               (:quick t :variant ("none" "low") :timeout 7)))))
            ;; As JSON, with the model; a text beyond ASCII whole.
            (pcase-let ((`(,status ,output ,_) (ask "« titre »" "--json")))
              (should (= status 0))
              (let ((answer (json-parse-string output :object-type 'alist)))
                (should (equal (alist-get 'model answer) "stub/quick"))
                (should (equal (alist-get 'name answer) "Stub Quick"))
                (should (equal (car (read-from-string (alist-get 'text answer)))
                               '("« titre »" nil (:quick nil :timeout 30))))))
            ;; Null, the model's default variant; a model named.
            (pcase-let ((`(,status ,output ,_) (ask "x" "--variant" "" "--model" "openai/gpt-6-luna")))
              (should (= status 0))
              (should (equal (nth 2 (car (read-from-string output)))
                             '(:quick nil :model "openai/gpt-6-luna" :variant nil :timeout 30))))
            ;; Imported by a Node.js program: the same answer, nothing run on import.
            (let ((importer (expand-file-name "importer.mjs" directory)))
              (let ((coding-system-for-write 'utf-8-unix))
                (with-temp-file importer
                  (insert (format "import { ask } from %S;\n" (concat "file:///" (string-trim-left (expand-file-name drover-cheap-program-test-program) "/")))
                          (format "console.log(JSON.stringify(await ask('« titre »', %s)));\n"
                                  (json-serialize (vconcat common '("--quick"))))
                          "await ask('x', ['--frobnicate']).catch(error => console.log(error.message.split('\\n')[0]));\n")))
              (with-temp-buffer
                (let ((coding-system-for-read 'utf-8))
                  (should (= (call-process "node" nil t nil importer) 0)))
                (let ((lines (split-string (buffer-string) "\n" t)))
                  (should (length= lines 2))
                  (let ((answer (json-parse-string (car lines) :object-type 'alist)))
                    (should (equal (alist-get 'model answer) "stub/quick"))
                    (should (equal (car (read-from-string (alist-get 'text answer)))
                                   '("« titre »" nil (:quick t :timeout 30)))))
                  (should (equal (cadr lines) "Unknown argument --frobnicate")))))
            ;; A failure: why, on the standard error, or in the JSON object.
            (pcase-let ((`(,status ,output ,errors) (ask "fail")))
              (should (= status 1))
              (should (equal output ""))
              (should (equal errors "drover-cheap: quota exceeded\n")))
            (pcase-let ((`(,status ,output ,_) (ask "fail" "--json")))
              (should (= status 1))
              (should (equal (json-parse-string output :object-type 'alist) '((failure . "quota exceeded")))))
            ;; No answer in time: the program gives up, and Emacs's request is cancelled.
            (pcase-let ((`(,status ,_ ,errors) (ask "hang" "--timeout" "1")))
              (should (= status 1))
              (should (equal errors "drover-cheap: no answer within 1 s\n")))
            (should (= (server 'test--cancelled) 1))
            (should (zerop (server '(hash-table-count drover-cheap--external))))
            ;; Nothing is left in the temporary directory.
            (should (equal (drover-cheap-program-test-left) left))
            ;; Emacs not there: why, at once.
            (pcase-let ((`(,status ,_ ,errors) (apply #'drover-cheap-program-test-run "x" "--emacsclient" client
                                                       "--server-file" (expand-file-name "nonesuch" directory) nil)))
              (should (= status 1))
              (should (string-prefix-p "drover-cheap: Emacs did not take the request: " errors)))
            (pcase-let ((`(,status ,_ ,errors) (drover-cheap-program-test-run "x" "--emacsclient"
                                                                              (expand-file-name "nonesuch" directory))))
              (should (= status 1))
              (should (string-search "cannot run" errors)))
            ;; Usage: no prompt, an unknown argument, a timeout not in seconds.
            (should (= (car (ask "  \n")) 2))
            (should (= (car (ask "x" "--frobnicate")) 2))
            (should (= (car (ask "x" "--timeout" "soon")) 2))
            (should (= (car (ask "x" "--model" "luna")) 2))
            (should (length= (server 'test--asked) 7)))
        (delete-process process)
        (kill-buffer (process-buffer process))
        (delete-directory directory t)))))

(provide 'drover-cheap-program-test)
;;; drover-cheap-program-test.el ends here
