;;; drover-drafts-terraform.el --- Terraform plans the user approves, applied once  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, convenience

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

;; An agent never applies a change of infrastructure on its own word.
;; It has drover plan it, through the tool drover-plan-create of
;; `drover-anvil': drover runs terraform plan where the agent says, on
;; this host or on another through ssh, saves the plan, and shows it to
;; the user as a draft (see `drover-drafts').  Once the user approved
;; it, drover applies that saved plan, and nothing else: Terraform does
;; what the plan says, and refuses one whose state changed since.
;;
;; The plan stays on the host it was made on, in a directory of its own
;; that its user alone reads, as a plan holds the values of variables in
;; clear.  drover keeps its SHA-256, and the host checks the file still
;; has it as the apply starts.  A plan is applied once: the host starts
;; no second apply of it, and however the first ended the plan is spent.
;; The apply runs on its own there, so that neither a connection lost
;; nor Emacs stopping ends it, and drover, back, learns how it went.
;; The program etc/drover-terraform.sh does all this on either host.
;;
;; The text shown is what terraform show tells of the plan, never cut.
;; Before it, what it destroys and replaces; after it, the commands the
;; provisioners of the changed resources run, which Terraform leaves out
;; of what it shows, read from the configuration the plan file holds.
;; What such a command does, as an Ansible playbook it runs, is not
;; known to Terraform nor told.
;;
;; The plan's secrets are named, never told: the agent gives the entry
;; of pass each variable comes from, which the shell reads as it plans
;; and again as it applies.  A plan the user leaves for
;; `drover-drafts-terraform-kept-days' is discarded, its file with it.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)
(require 'drover-core)
(require 'drover-command)
(require 'drover-drafts)

;;;; Options

(defcustom drover-drafts-terraform-kept-days 7
  "Days a plan waits for the user, after which it is discarded.
Its file, which may hold secrets, is deleted then."
  :type 'natnum
  :group 'drover)

(defcustom drover-drafts-terraform-plan-seconds 900
  "Seconds Terraform may take to plan."
  :type 'natnum
  :group 'drover)

(defcustom drover-drafts-terraform-watch-hours 24
  "Hours drover asks a host it cannot reach how an apply there went."
  :type 'natnum
  :group 'drover)

(defconst drover-drafts-terraform-arguments
  '(("target" . value) ("target-file" . value) ("exclude" . value) ("exclude-file" . value)
    ("replace" . value) ("var" . value) ("var-file" . value) ("parallelism" . value)
    ("generate-config-out" . value) ("lock-timeout" . value)
    ("destroy" . flag) ("refresh-only" . flag) ("refresh" . flag) ("lock" . flag)
    ("compact-warnings" . flag) ("concise" . flag))
  "The arguments of a plan an agent may give, by name.
With `value', one is given as -NAME=VALUE; with `flag', as -NAME, or
-NAME=true or -NAME=false.  Where the plan and the state are written is
drover's to say, and so is what it prints.")

;;;; Where a plan is made, and with what

(defun drover-drafts-terraform--line (value what &optional limit)
  "Return VALUE trimmed, WHAT the user reads it as, or nil when blank.
Signal an error for one that is no line of LIMIT characters."
  (cond
   ((or (null value) (and (stringp value) (string-blank-p value))) nil)
   ((not (stringp value)) (error "%s must be text" what))
   ((string-match-p "[[:cntrl:]]" value) (error "%s holds a line break or a control character" what))
   ((length> value (or limit drover-drafts-field-limit)) (error "%s is too long" what))
   (t (substring-no-properties (string-trim value)))))

(defun drover-drafts-terraform--host (value)
  "Return the host VALUE names, as ssh takes it, or nil for this one.
Signal why it is no host's name otherwise."
  (when-let* ((host (drover-drafts-terraform--line value "host" 200)))
    (unless (string-match-p "\\`[A-Za-z0-9_][A-Za-z0-9_.@-]*\\'" host)
      (error "Host must be the name of a host, as ssh takes it: %s" host))
    (unless (or (drover-host-local-p host) (equal host "localhost"))
      host)))

(defun drover-drafts-terraform--directory (value host base)
  "Return the directory VALUE names on HOST, or signal why it names none.
HOST is nil for this one, where a relative directory is of BASE."
  (let ((directory (or (drover-drafts-terraform--line value "directory")
                       (error "Name the directory of the configuration to plan"))))
    (cond
     ((not host)
      (let ((directory (directory-file-name (expand-file-name (drover--native-file-name directory)
                                                              (or base default-directory)))))
        (unless (and (not (file-remote-p directory)) (file-directory-p directory))
          (error "No such directory: %s" directory))
        directory))
     ((string-match-p "\\`\\(?:/\\|~\\(?:/\\|\\'\\)\\|[A-Za-z]:[/\\]\\)" directory) directory)
     (t (error "A directory of %s is named whole, as /srv/infra or ~/infra: %s" host directory)))))

(defun drover-drafts-terraform--program (value)
  "Return the program VALUE names, terraform by default.
Signal why it is no Terraform otherwise."
  (let ((program (or (drover-drafts-terraform--line value "terraform") "terraform")))
    (unless (member (downcase (file-name-base program)) '("terraform" "tofu"))
      (error "The program must be terraform or tofu, or the path of one: %s" program))
    (unless (or (string-match-p "\\`[A-Za-z.]+\\'" program)
                (string-match-p "\\`\\(?:/\\|~/\\|[A-Za-z]:[/\\]\\)" program))
      (error "The path of Terraform is named whole: %s" program))
    program))

(defun drover-drafts-terraform--argument (value)
  "Return VALUE, an argument of a plan, or signal why it is none to give."
  (let* ((argument (or (drover-drafts-terraform--line value "An argument") (error "An argument is empty")))
         (parts (and (string-match "\\`--?\\([a-z-]+\\)\\(?:=\\(.*\\)\\)?\\'" argument)
                     (list (match-string 1 argument) (match-string 2 argument))))
         (takes (alist-get (car parts) drover-drafts-terraform-arguments nil nil #'equal)))
    (pcase takes
      ('nil (error "%s is no argument drover gives a plan; these are: %s" argument
                   (mapconcat (lambda (spec) (concat "-" (car spec) (and (eq (cdr spec) 'value) "=…")))
                              drover-drafts-terraform-arguments ", ")))
      ('value (when (string-empty-p (or (cadr parts) ""))
                (error "-%s takes its value after an equal sign: -%s=…" (car parts) (car parts))))
      ('flag (unless (member (cadr parts) '(nil "true" "false"))
               (error "-%s is given alone, or as =true or =false" (car parts)))))
    (concat "-" (string-trim-left argument "-+"))))

(defun drover-drafts-terraform--variable (value what)
  "Return VALUE, NAME=TEXT, as (NAME . TEXT), or signal why it is no variable.
WHAT names the list it is of."
  (let ((line (or (drover-drafts-terraform--line value what) (error "A variable of %s is empty" what))))
    (unless (string-match "\\`\\([A-Za-z_][A-Za-z0-9_]*\\)=\\(.+\\)\\'" line)
      (error "A variable of %s is given as NAME=VALUE: %s" what (drover-bound-line line 100)))
    (let ((name (match-string 1 line))
          (text (match-string 2 line)))
      (when (string-match-p "\\`\\(?:TF_CLI_ARGS\\|DROVER_\\|drover_\\)" name)
        (error "%s is not the agent's to set: give arguments instead" name))
      (cons name text))))

(defun drover-drafts-terraform-check-to (given &optional base)
  "Return where a plan is made and with what, as GIVEN tells.
Signal why it cannot be.  GIVEN is a plist: :directory, relative to
BASE when of this host; :host, as ssh takes it, nil for this one;
:arguments, a list; :environment and :secrets, lists of NAME=VALUE,
the value of a secret the entry of pass holding it; :program,
terraform by default.  The value is a plist, as a draft keeps it."
  (let* ((host (drover-drafts-terraform--host (plist-get given :host)))
         (secrets (mapcar (lambda (value) (drover-drafts-terraform--variable value "secrets"))
                          (plist-get given :secrets)))
         (environment (mapcar (lambda (value) (drover-drafts-terraform--variable value "environment"))
                              (plist-get given :environment))))
    (dolist (field '(:arguments :secrets :environment))
      (when (length> (plist-get given field) 200)
        (error "%s holds more than 200" (substring (symbol-name field) 1))))
    (dolist (secret secrets)
      (when (string-match-p "\\`[-/]\\|\\(?:\\`\\|/\\)\\.\\.\\(?:/\\|\\'\\)" (cdr secret))
        (error "%s names no entry of pass: %s" (car secret) (cdr secret)))
      (when (assoc (car secret) environment)
        (error "%s is both of environment and of secrets" (car secret))))
    (list :directory (drover-drafts-terraform--directory (plist-get given :directory) host base)
          :host host
          :program (drover-drafts-terraform--program (plist-get given :program))
          :arguments (mapcar #'drover-drafts-terraform--argument (plist-get given :arguments))
          :environment environment :secrets secrets)))

(defun drover-drafts-terraform-origin (directory host)
  "Return what tells the call that made a plan, given DIRECTORY and HOST.
As the call gave them.  See the :origin of a draft."
  (secure-hash 'sha1 (encode-coding-string
                      (concat "terraform\0" (if (stringp directory) (string-trim directory) "") "\0"
                              (if (stringp host) (string-trim host) ""))
                      'utf-8)))

;;;; Running the program

(defun drover-drafts-terraform--quote (text)
  "Return TEXT as one word of a POSIX shell."
  (concat "'" (string-replace "'" "'\\''" text) "'"))

(defun drover-drafts-terraform--shell ()
  "Return the POSIX shell running the program here, or signal an error."
  (or drover-command-shell (executable-find "sh")
      (error "No POSIX shell here to run Terraform with")))

(defun drover-drafts-terraform--directory-make ()
  "Return a new directory for what a run of the program tells, its user's alone.
Those an Emacs stopped left there, a day old, go first."
  (let ((root (expand-file-name "drafts/terraform/" drover-state-directory)))
    (make-directory root t)
    (set-file-modes root #o700)
    (dolist (old (directory-files root t "\\`run-"))
      (when (time-less-p (file-attribute-modification-time (file-attributes old)) (time-subtract nil 86400))
        (ignore-errors (delete-directory old t))))
    (let ((directory (make-temp-file (expand-file-name "run-" root) t)))
      (set-file-modes directory #o700)
      directory)))

(defun drover-drafts-terraform--run (command arguments to seconds callback)
  "Run COMMAND of the program with ARGUMENTS, for a plan made as TO tells.
On its host, SECONDS at most, then call CALLBACK with the result, as
`drover-command-run' tells it, and the directory holding what the
command told, deleted after.  The variables of TO are set, their
secrets read from pass by the shell, never by Emacs."
  (let* ((directory (drover-drafts-terraform--directory-make))
         (spec (expand-file-name "spec" directory))
         (program (or (drover-command-program "drover-terraform.sh")
                      (error "No etc/drover-terraform.sh beside drover's files"))))
    (condition-case err
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region
             (concat (mapconcat (pcase-lambda (`(,name . ,value))
                                  (format "export %s=%s\n" name (drover-drafts-terraform--quote value)))
                                (append '(("TF_IN_AUTOMATION" . "1") ("TF_INPUT" . "0") ("CHECKPOINT_DISABLE" . "1"))
                                        (plist-get to :environment))
                                "")
                     "drover_command=" (drover-drafts-terraform--quote command) "\n"
                     "set -- " (mapconcat #'drover-drafts-terraform--quote arguments " ") "\n")
             nil spec nil 'silent))
          (let ((drover-command-timeout seconds))
            (drover-command-run
             (format "terraform %s" command)
             (append (list (drover-drafts-terraform--shell) program "run" (or (plist-get to :host) "-") directory spec)
                     (mapcan (lambda (secret) (list (car secret) (cdr secret))) (plist-get to :secrets)))
             (lambda (result)
               (unwind-protect
                   (funcall callback result directory)
                 (ignore-errors (delete-directory directory t))))
             directory)))
      (error (ignore-errors (delete-directory directory t))
             (signal (car err) (cdr err))))))

(defun drover-drafts-terraform--why (result to)
  "Return why RESULT, of a run for a plan made as TO tells, failed: a text."
  (let ((errors (string-trim (or (plist-get result :errors) "")))
        (host (plist-get to :host)))
    (cond
     ((plist-get result :failure)
      (concat (if host (concat host ": ") "") (plist-get result :failure)))
     ((and host (eql (plist-get result :exit) 255))
      (format "%s was not reached: %s" host (if (string-empty-p errors) "ssh told nothing" errors)))
     ((string-empty-p errors) (format "it ended with status %s" (plist-get result :exit)))
     (t errors))))

;;;; Making a plan

(defun drover-drafts-terraform-plan (session to origin callback)
  "Have Terraform plan as TO tells, for SESSION's agent, then call CALLBACK.
TO is as `drover-drafts-terraform-check-to' returns it, ORIGIN as
`drover-drafts-terraform-origin' does.  CALLBACK gets (:draft DRAFT),
the draft of the plan, (:unchanged t) when nothing would change, or
\(:failure WHY).  Return at once."
  (let ((id (substring (secure-hash 'sha256 (format "%s %s %s %s" (random) (float-time) (emacs-pid)
                                                    (drover-session-key session)))
                       0 24)))
    (drover-drafts-terraform--run
     "plan" (append (list id (number-to-string (1+ drover-drafts-terraform-kept-days))
                          (plist-get to :program) (plist-get to :directory))
                    (plist-get to :arguments))
     to drover-drafts-terraform-plan-seconds
     (lambda (result directory)
       (funcall callback
                (pcase (plist-get result :exit)
                  (0 (condition-case err
                         (list :draft (drover-drafts-terraform--draft session to origin id directory))
                       (error (drover-drafts-terraform--delete id to)
                              (list :failure (drover-error-message err)))))
                  (10 (list :unchanged t))
                  (_ (list :failure (drover-drafts-terraform--why result to)))))))))

(defun drover-drafts-terraform--draft (session to origin id directory)
  "Make the draft of the plan of run ID, whose files are in DIRECTORY.
For SESSION, TO and ORIGIN as `drover-drafts-terraform-plan' takes them."
  (let* ((text (drover-drafts-terraform--text directory))
         (limit (alist-get 'terraform drover-drafts-text-limits)))
    (when (length> text limit)
      (error "The plan's text holds %d characters, and drover shows the user %d at most, never a part of a plan: plan fewer resources at once, with -target"
             (length text) limit))
    (prog1 (drover-drafts-create session 'terraform to (drover-drafts-check-text 'terraform text) nil
                                 (list :run id :digest (drover-drafts--digest (expand-file-name "plan" directory)))
                                 origin)
      (drover-drafts-terraform-expire))))

;;;; What the user reads

(defun drover-drafts-terraform--read (file)
  "Return the text of FILE, as UTF-8, or \"\" without one."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (when (file-readable-p file)
        (insert-file-contents file)))
    (buffer-string)))

(defconst drover-drafts-terraform--commands-heading
  "The provisioners of these resources run, which Terraform leaves out of the plan above:"
  "The line before the commands of the provisioners a plan runs.")

(defun drover-drafts-terraform--names (names)
  "Return NAMES, of resources, as a line names them, the first twenty."
  (concat (string-join (seq-take names 20) ", ")
          (if (length> names 20) (format " and %d more" (- (length names) 20)) "")))

(defun drover-drafts-terraform--text (directory)
  "Return the text the user reads of the plan whose files are in DIRECTORY.
Its head, the lines before the first blank one, tells what it changes
in short; then comes what Terraform shows of it, whole; then the
commands its provisioners run."
  (let* ((shown (string-trim (drover-drafts-terraform--read (expand-file-name "plan.txt" directory)) "[\n\r]+"))
         (json (with-temp-buffer
                 (let ((coding-system-for-read 'utf-8))
                   (insert-file-contents (expand-file-name "plan.json" directory)))
                 (json-parse-buffer :object-type 'hash-table :array-type 'list :null-object nil :false-object nil)))
         (changes (drover-drafts-terraform--changes json))
         (destroyed (seq-filter (lambda (change) (and (plist-get change :deletes) (not (plist-get change :creates))))
                                changes))
         (replaced (seq-filter (lambda (change) (and (plist-get change :deletes) (plist-get change :creates)))
                               changes))
         (commands (drover-drafts-terraform--commands json changes (expand-file-name "plan" directory)))
         (names (lambda (changes)
                  (drover-drafts-terraform--names (mapcar (lambda (change) (plist-get change :address)) changes)))))
    (when (string-empty-p shown)
      (error "Terraform shows nothing of the plan"))
    (concat
     (string-join
      (delq nil (list (drover-drafts-terraform--summary shown)
                      (and destroyed (format "Destroys: %s." (funcall names destroyed)))
                      (and replaced (format "Destroys and makes again: %s." (funcall names replaced)))
                      (and commands (format "Runs commands of: %s.  They follow the plan."
                                            (drover-drafts-terraform--names (mapcan (lambda (entry) (copy-sequence (car entry)))
                                                                                    commands))))))
      "\n")
     "\n\n" shown "\n"
     (if commands
         (concat "\n" drover-drafts-terraform--commands-heading "\n"
                 (mapconcat (lambda (entry)
                              (format "\n  # %s\n%s\n" (drover-drafts-terraform--names (car entry))
                                      (replace-regexp-in-string "^\\([^\n]\\)" "  \\1" (cdr entry))))
                            commands ""))
       ""))))

(defun drover-drafts-terraform--summary (shown)
  "Return the line of SHOWN, what Terraform shows of a plan, that counts."
  (cond ((string-match "^Plan: .*$" shown) (match-string 0 shown))
        ((string-match-p "^Changes to Outputs:" shown) "Changes outputs alone, no resource.")
        (t "Changes no resource, only what the state says.")))

(defun drover-drafts-terraform--changes (json)
  "Return the changes of resources JSON, a plan's, makes, in order.
Each a plist: :address; :module and :name, which name the resource in
the configuration; :creates and :deletes."
  (seq-keep (lambda (change)
              (let* ((actions (gethash "actions" (or (gethash "change" change) (make-hash-table))))
                     (creates (member "create" actions))
                     (deletes (member "delete" actions)))
                (when (or creates deletes)
                  (list :address (gethash "address" change)
                        :module (drover-drafts-terraform--module (gethash "module_address" change))
                        :name (format "%s.%s" (gethash "type" change) (gethash "name" change))
                        :creates (and creates t) :deletes (and deletes t)))))
            (gethash "resource_changes" json)))

(defun drover-drafts-terraform--module (address)
  "Return the path in the configuration of the module of ADDRESS, or \"\".
As the plan file names it: module.a[\"x\"].module.b is a.b."
  (let ((names (replace-regexp-in-string "\\[\\(?:\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\|[0-9]+\\)\\]" "" (or address "") t t)))
    (string-replace ".module." "." (string-remove-prefix "module." names))))

(defun drover-drafts-terraform--configured (json)
  "Return the resources of the configuration JSON, a plan's, holds.
A hash table: the key is (MODULE . NAME), as `drover-drafts-terraform--changes'
names them, the value the resource's own table."
  (let ((found (make-hash-table :test #'equal)))
    (cl-labels ((walk (module path)
                  (dolist (resource (gethash "resources" module))
                    (puthash (cons path (format "%s.%s" (gethash "type" resource) (gethash "name" resource)))
                             resource found))
                  (when-let* ((calls (gethash "module_calls" module)))
                    (maphash (lambda (name call)
                               (when-let* ((inner (gethash "module" call)))
                                 (walk inner (if (string-empty-p path) name (concat path "." name)))))
                             calls))))
      (when-let* ((configuration (gethash "configuration" json))
                  (root (gethash "root_module" configuration)))
        (walk root "")))
    found))

(defun drover-drafts-terraform--commands (json changes plan)
  "Return the provisioners CHANGES run, as (ADDRESSES . TEXT) each.
JSON is what Terraform tells of the plan, PLAN its file, whose
configuration gives them as written.  A provisioner not found there is
told by what JSON knows of it."
  (let ((configured (drover-drafts-terraform--configured json))
        (sources (make-hash-table :test #'equal))
        (found nil))
    (dolist (change changes)
      (when-let* ((key (cons (plist-get change :module) (plist-get change :name)))
                  (resource (gethash key configured))
                  (told (gethash "provisioners" resource)))
        (let* ((module (car key))
               (blocks (alist-get (cdr key)
                                  (with-memoization (gethash module sources)
                                    (or (drover-drafts-terraform--sources plan module) '(nil)))
                                  nil nil #'equal))
               (texts (if blocks
                          (seq-keep (lambda (block)
                                      (and (plist-get change (if (plist-get block :destroys) :deletes :creates))
                                           (plist-get block :text)))
                                    blocks)
                        (mapcar #'drover-drafts-terraform--told-provisioner told))))
          (when texts
            (let* ((text (string-join texts "\n"))
                   (entry (seq-find (lambda (entry) (and (equal (nth 0 entry) key) (equal (nth 2 entry) text))) found)))
              (if entry
                  (setf (nth 1 entry) (append (nth 1 entry) (list (plist-get change :address))))
                (push (list key (list (plist-get change :address)) text) found)))))))
    (mapcar (lambda (entry) (cons (nth 1 entry) (nth 2 entry))) (nreverse found))))

(defun drover-drafts-terraform--told-provisioner (provisioner)
  "Return PROVISIONER, as the JSON of a plan tells it, as a text.
For one whose configuration was not read: what is constant of it, and
what the rest is built from."
  (let ((lines nil))
    (when-let* ((expressions (gethash "expressions" provisioner)))
      (maphash (lambda (name expression)
                 (push (format "  %s = %s" name
                               (cond ((not (hash-table-p expression)) "…")
                                     ((gethash "constant_value" expression)
                                      (json-serialize (let ((value (gethash "constant_value" expression)))
                                                        (if (listp value) (vconcat value) value))))
                                     (t (format "built from %s" (string-join (gethash "references" expression) ", ")))))
                       lines))
               expressions))
    (format "provisioner \"%s\" {\n%s\n}  # its configuration was not read" (gethash "type" provisioner)
            (string-join (nreverse lines) "\n"))))

(defun drover-drafts-terraform--sources (plan module)
  "Return the provisioners of the resources of MODULE that PLAN, a file, holds.
An alist: the key is TYPE.NAME, the value a list of (:text TEXT
:destroys DESTROYS), DESTROYS non-nil for one run as the resource is
destroyed.  Nil when the file does not read."
  (condition-case err
      (mapcan (lambda (entry) (drover-drafts-terraform--provisioners (cdr entry)))
              (drover-drafts-terraform--zip
               plan (concat "\\`tfconfig/m-" (regexp-quote module) "/[^/]+\\.\\(?:tf\\|tofu\\)\\'")))
    (error (drover-message "The configuration of a plan did not read: %s" (drover-error-message err))
           nil)))

;;;;; The plan file, a zip

(defun drover-drafts-terraform--number (position bytes)
  "Return the number BYTES long at POSITION of this buffer, least byte first."
  (cl-loop for index below bytes
           sum (ash (char-after (+ position index)) (* 8 index))))

(defun drover-drafts-terraform--zip (file wanted)
  "Return the entries of FILE, a zip, named as WANTED, as (NAME . TEXT)."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (goto-char (point-max))
    (unless (search-backward "PK\5\6" nil t)
      (error "It is no zip"))
    (let ((position (1+ (drover-drafts-terraform--number (+ (point) 16) 4)))
          (entries nil))
      (dotimes (_ (drover-drafts-terraform--number (+ (point) 10) 2))
        (let* ((size (drover-drafts-terraform--number (+ position 20) 4))
               (length (drover-drafts-terraform--number (+ position 28) 2))
               (name (buffer-substring (+ position 46) (+ position 46 length)))
               (local (1+ (drover-drafts-terraform--number (+ position 42) 4))))
          (when (string-match-p wanted name)
            (let ((start (+ local 30 (drover-drafts-terraform--number (+ local 26) 2)
                            (drover-drafts-terraform--number (+ local 28) 2))))
              (push (cons name (drover-drafts-terraform--inflate
                                (drover-drafts-terraform--number (+ position 10) 2)
                                (buffer-substring start (+ start size))
                                (concat (buffer-substring (+ position 16) (+ position 20))
                                        (buffer-substring (+ position 24) (+ position 28)))))
                    entries)))
          (setq position (+ position 46 length (drover-drafts-terraform--number (+ position 30) 2)
                            (drover-drafts-terraform--number (+ position 32) 2)))))
      (nreverse entries))))

(defun drover-drafts-terraform--inflate (method data trailer)
  "Return the text DATA, of a zip, holds, compressed by METHOD.
TRAILER is its checksum and its length, with which Emacs reads DATA as
a gzip file's."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (pcase method
      (0 (insert data))
      (8 (insert (unibyte-string 31 139 8 0 0 0 0 0 0 255) data trailer)
         (unless (and (zlib-available-p) (zlib-decompress-region (point-min) (point-max)))
           (error "An entry did not inflate")))
      (_ (error "An entry is compressed by a method unknown, %s" method)))
    (decode-coding-string (buffer-string) 'utf-8)))

;;;;; The configuration, as written

;; Read as far as to tell a block from a string, a comment or a heredoc
;; holding braces.

(defun drover-drafts-terraform--skip ()
  "Move past the comment, string or heredoc at point; return nil if none is."
  (cond
   ((looking-at "#\\|//") (forward-line 1) t)
   ((looking-at "/\\*") (search-forward "*/") t)
   ((looking-at "\"") (drover-drafts-terraform--skip-string) t)
   ((looking-at "<<-?\\([A-Za-z_][A-Za-z0-9_-]*\\)[ \t]*\r?\n")
    (let ((end (match-string 1)))
      (goto-char (match-end 0))
      (re-search-forward (concat "^[ \t]*" (regexp-quote end) "[ \t]*\r?$")))
    t)))

(defun drover-drafts-terraform--skip-string ()
  "Move past the string at point, and what it interpolates."
  (forward-char 1)
  (while (not (eq (char-after) ?\"))
    (cond ((eobp) (error "A string of the configuration does not end"))
          ((eq (char-after) ?\\) (forward-char 2))
          ((looking-at "\\$\\${\\|%%{") (goto-char (match-end 0)))
          ((looking-at "[$%]{") (goto-char (match-end 0)) (drover-drafts-terraform--skip-block))
          (t (forward-char 1) (skip-chars-forward "^\"\\\\$%"))))
  (forward-char 1))

(defun drover-drafts-terraform--skip-block ()
  "Move past the brace closing the one before point."
  (let ((depth 1))
    (while (> depth 0)
      (cond ((eobp) (error "A block of the configuration does not end"))
            ((drover-drafts-terraform--skip))
            (t (pcase (char-after) (?{ (cl-incf depth)) (?} (cl-decf depth)))
               (forward-char 1)
               (when (> depth 0) (skip-chars-forward "^{}\"#/<")))))))

(defun drover-drafts-terraform--blocks (start end regexp)
  "Return the blocks from START to END whose first words match REGEXP.
Each is (WORDS START BODY-START BODY-END END); those inside one are not
looked for."
  (goto-char start)
  (let ((blocks nil)
        (from start))
    (while (< (point) end)
      (cond
       ((drover-drafts-terraform--skip))
       ((eq (char-after) ?{)
        (let* ((brace (point))
               (first (save-excursion
                        (goto-char (max from (line-beginning-position)))
                        (skip-chars-forward " \t\n\r" brace)
                        (point)))
               (words (string-trim (buffer-substring-no-properties first brace))))
          (forward-char 1)
          (drover-drafts-terraform--skip-block)
          (when (string-match-p regexp words)
            (push (list words first (1+ brace) (1- (point)) (point)) blocks))
          (setq from (point))))
       (t (forward-char 1) (skip-chars-forward "^{\"#/<" end))))
    (goto-char end)
    (nreverse blocks)))

(defun drover-drafts-terraform--provisioners (text)
  "Return the provisioners of the resources TEXT, a file's, defines.
As `drover-drafts-terraform--sources' does."
  (with-temp-buffer
    (insert text)
    (let ((name "\"?\\([A-Za-z0-9_-]+\\)\"?"))
      (seq-keep
       (pcase-lambda (`(,words ,_ ,start ,end ,_))
         (when-let* (((string-match (concat "\\`resource[ \t]+" name "[ \t]+" name) words))
                     (key (format "%s.%s" (match-string 1 words) (match-string 2 words)))
                     (inside (drover-drafts-terraform--blocks start end "\\`provisioner[ \t]+\"")))
           (cons key
                 (mapcar (pcase-lambda (`(,_ ,first ,body ,last ,stop))
                           (list :text (drover-drafts-terraform--dedent first stop)
                                 :destroys (save-excursion
                                             (goto-char body)
                                             (re-search-forward "^[^#\n]*\\_<when[ \t]*=[ \t]*\"?destroy\\_>" last t))))
                         inside))))
       (drover-drafts-terraform--blocks (point-min) (point-max) "\\`resource[ \t]")))))

(defun drover-drafts-terraform--dedent (start end)
  "Return the text from START to END, less its first line's indentation."
  (let ((indentation (save-excursion
                       (goto-char start)
                       (buffer-substring-no-properties (line-beginning-position) start))))
    (if (string-match-p "\\`[ \t]*\\'" indentation)
        (replace-regexp-in-string (concat "^" (regexp-quote indentation)) ""
                                  (buffer-substring-no-properties start end))
      (buffer-substring-no-properties start end))))

(defun drover-drafts-terraform-fontify (text)
  "Return TEXT, of a plan, each line in the face of what it changes."
  (with-temp-buffer
    (insert text)
    (let ((end (save-excursion
                 (goto-char (point-min))
                 (if (search-forward (concat "\n" drover-drafts-terraform--commands-heading "\n") nil t)
                     (match-beginning 0)
                   (point-max)))))
      (goto-char (point-min))
      (while (re-search-forward "^\\(?:\\(Destroys.*\\)\\|  # \\(.*\\)\\| *\\(-/\\+\\|\\+/-\\|[-+~]\\) .*\\)$" nil t)
        (when-let* ((face (cond ((match-beginning 1) 'error)
                                ((match-beginning 2) 'bold)
                                ((> (match-beginning 0) end) nil)
                                ((equal (match-string 3) "+") 'success)
                                ((equal (match-string 3) "~") 'warning)
                                (t 'error))))
          (put-text-property (match-beginning 0) (match-end 0) 'font-lock-face face)
          (put-text-property (match-beginning 0) (match-end 0) 'face face))))
    (buffer-string)))

;;;; Applying a plan

(defun drover-drafts-terraform-apply (draft callback)
  "Apply the plan DRAFT saved, once, then call CALLBACK with how it went.
See `drover-drafts-senders'.  Its host refuses a plan whose file changed
and one it applied already; Terraform, one whose state changed."
  (let ((to (plist-get draft :to))
        (plan (plist-get draft :plan)))
    (drover-drafts-terraform--run
     "apply" (list (plist-get plan :run) (plist-get plan :digest) (plist-get to :program) (plist-get to :directory))
     to 120
     (lambda (result _directory)
       (pcase (plist-get result :exit)
         ((or 0 13) (drover-drafts-terraform-watch draft callback))
         (12 (funcall callback (list :failure (drover-drafts-terraform--why result to))))
         (14 (funcall callback (list :failure (concat (drover-drafts-terraform--why result to) "; make another plan")
                                     :spent t)))
         ;; Whether it started is not known: its host tells.
         (_ (drover-drafts-terraform-watch draft callback (drover-drafts-terraform--why result to))))))))

(defvar drover-drafts-terraform--watched (make-hash-table :test #'equal)
  "The runs whose apply is followed, by identifier.")

(defun drover-drafts-terraform-watch (draft callback &optional why)
  "Follow the apply of the plan DRAFT, then call CALLBACK with how it went.
WHY tells why it may not have started, or is nil.  An apply followed
already is left to who follows it, and CALLBACK not called."
  (let ((run (plist-get (plist-get draft :plan) :run)))
    (unless (gethash run drover-drafts-terraform--watched)
      (puthash run t drover-drafts-terraform--watched)
      (drover-drafts-terraform--ask draft
                                    (lambda (outcome)
                                      (remhash run drover-drafts-terraform--watched)
                                      (funcall callback outcome))
                                    why nil))))

(defun drover-drafts-terraform--ask (draft callback why lost)
  "Ask how the apply of the plan DRAFT goes, until it ended, then call CALLBACK.
WHY is as `drover-drafts-terraform-watch' takes it.  LOST is when its
host stopped answering, or nil: it is asked again, less and less often,
for `drover-drafts-terraform-watch-hours'."
  (let* ((to (plist-get draft :to))
         (again (lambda (seconds lost)
                  (run-at-time seconds nil
                               (lambda ()
                                 (drover-with-reporting "terraform apply"
                                   (condition-case err
                                       (drover-drafts-terraform--ask draft callback why lost)
                                     (error (funcall callback (list :failure (drover-error-message err) :spent t))))))))))
    (drover-drafts-terraform--run
     "wait" (list (plist-get (plist-get draft :plan) :run) "40") (list :host (plist-get to :host)) 90
     (lambda (result directory)
       (let* ((told (and (eql (plist-get result :exit) 0)
                         (drover-drafts-terraform--read (expand-file-name "told" directory))))
              (state (and told (car (split-string told "\n"))))
              (log (and told (string-trim (substring told (min (length told) (1+ (length state)))))))
              (report (and log (not (string-empty-p log)) (drover-bound-text log 200 8000 t))))
         (pcase state
           ((or 'nil "")
            (let* ((first (null lost))
                   (lost (or lost (float-time)))
                   (since (- (float-time) lost)))
              (if (> since (* 3600 drover-drafts-terraform-watch-hours))
                  (funcall callback (list :failure (format "how it ended is not known, look before planning again: %s"
                                                           (drover-drafts-terraform--why result to))
                                          :spent t))
                (when first
                  (drover-message "%s: asked again how its apply goes, as %s" (drover-drafts-name draft)
                                  (drover-bound-line (drover-drafts-terraform--why result to) 200)))
                (funcall again (min 300 (max 10 (/ since 4))) lost))))
           ("running" (funcall again 1 nil))
           ("ended 0"
            (funcall callback (list :label (if (string-match "^Apply complete!.*$" (or log ""))
                                               (match-string 0 log)
                                             "Terraform ended well")
                                    :report report)))
           ("unstarted" (funcall callback (list :failure (or why "its apply did not start"))))
           ("gone" (funcall callback (list :failure "its host no longer knows it; make another plan" :spent t)))
           ("died"
            (funcall callback (list :failure "its apply stopped before Terraform ended: look at what it did, and at the lock of the state, before planning again"
                                    :spent t :report report)))
           (_ (funcall callback (list :failure (concat (string-remove-suffix "." (drover-drafts-terraform--error log state))
                                                       "; make another plan")
                                      :spent t :report report)))))))))

(defun drover-drafts-terraform--error (log state)
  "Return the first error LOG, of an apply, tells, as a line, else STATE."
  (if (and log (string-match "^[│ ]*\\(Error: \\(?:.*\n?\\)\\{1,8\\}\\)" log))
      (drover-bound-line (string-join (split-string (replace-regexp-in-string "[│╷╵]" " " (match-string 1 log))
                                                    "[ \t\n]+" t)
                                      " ")
                         400)
    (format "Terraform failed, %s" state)))

(defun drover-drafts-terraform-resume ()
  "Follow the applies left running as Emacs stopped, and discard old plans.
Their sessions are told how they went."
  (drover-with-reporting "terraform plans"
    (pcase-dolist (`(,key . ,draft) (drover-drafts--open-plans))
      (when (eq (plist-get draft :status) 'sending)
        (drover-with-reporting "terraform apply"
          (drover-drafts-terraform-watch
           draft (lambda (outcome)
                   (drover-with-reporting "terraform apply"
                     (drover-drafts-settle key (plist-get draft :id) outcome t)))))))
    (drover-drafts-terraform-expire)))

;;;; Letting plans go

(defun drover-drafts-terraform--delete (id to)
  "Delete what the host of TO keeps of the run ID.
A host not reached keeps it until it is next asked for a plan, a day
past `drover-drafts-terraform-kept-days' at least."
  (drover-with-reporting "terraform plans"
    (drover-drafts-terraform--run "discard" (list id) (list :host (plist-get to :host)) 60 #'ignore)))

(defun drover-drafts-terraform-forget (draft)
  "Delete the file of the plan DRAFT, which is not to be applied."
  (drover-drafts-terraform--delete (plist-get (plist-get draft :plan) :run) (plist-get draft :to)))

(defvar drover-drafts-terraform--timer nil
  "The timer discarding the next plan to have waited too long, or nil.")

(defun drover-drafts-terraform-expire ()
  "Discard the plans that waited `drover-drafts-terraform-kept-days'.
And come back for the next one."
  (drover-with-reporting "terraform plans"
    (when (timerp drover-drafts-terraform--timer)
      (cancel-timer drover-drafts-terraform--timer))
    (setq drover-drafts-terraform--timer nil)
    (let ((kept (* 86400 drover-drafts-terraform-kept-days))
          (next nil))
      (pcase-dolist (`(,key . ,draft) (drover-drafts--open-plans))
        (when (memq (plist-get draft :status) '(draft approved))
          (let ((left (- (+ (plist-get draft :created) kept) (float-time))))
            (if (> left 0)
                (setq next (min left (or next left)))
              (drover-drafts-discard key (plist-get draft :id) 'drover
                                     (format "it waited %d days, and its file may hold secrets"
                                             drover-drafts-terraform-kept-days))))))
      (when next
        (setq drover-drafts-terraform--timer
              (run-at-time (+ next 1) nil #'drover-drafts-terraform-expire))))))

;;;; The buffer showing a plan

(defvar-local drover-drafts-terraform--shown nil
  "The plan this buffer shows, as (KEY NUMBER SESSION).")

(defvar-keymap drover-drafts-terraform-mode-map
  :doc "Keys of the buffer showing a plan."
  :parent special-mode-map
  "C-c C-c" #'drover-drafts-send-now
  "C-c C-a" #'drover-drafts-approve-toggle
  "C-c C-k" #'drover-drafts-discard-at-point)

(define-derived-mode drover-drafts-terraform-mode special-mode "Plan"
  "Mode of the buffer showing a plan of Terraform, to read whole.
\\<drover-drafts-terraform-mode-map>
\\[drover-drafts-send-now] applies it, after asking.
\\[drover-drafts-approve-toggle] approves it for its agent, or withdraws that.
\\[drover-drafts-discard-at-point] discards it.
\\[quit-window] closes the buffer."
  (setq-local header-line-format '(:eval (drover-drafts-terraform--header))
              truncate-lines nil
              revert-buffer-function (lambda (&rest _) (drover-drafts-terraform--show))
              drover-drafts-at-point-function
              (lambda ()
                (and drover-drafts-terraform--shown
                     (cons (nth 2 drover-drafts-terraform--shown) (nth 1 drover-drafts-terraform--shown))))))

(defun drover-drafts-terraform--header ()
  "Return the header line of the buffer showing a plan."
  (pcase-let ((`(,key ,number ,_) drover-drafts-terraform--shown))
    (if-let* ((draft (drover-drafts-get key number)))
        (string-replace
         "%" "%%"
         (concat (format " Plan #%d · %s · %s" number (drover-drafts-to-text draft) (drover-drafts-status-word draft))
                 (if (memq (plist-get draft :status) '(draft approved))
                     (concat "   "
                             (substitute-command-keys
                              (format "\\<drover-drafts-terraform-mode-map>\\[drover-drafts-send-now] apply · \\[drover-drafts-approve-toggle] %s · \\[drover-drafts-discard-at-point] discard · \\[quit-window] close"
                                      (if (eq (plist-get draft :status) 'approved) "withdraw the approval" "approve"))))
                   "")))
      (format " Plan #%s is gone" number))))

(defun drover-drafts-terraform--show ()
  "Show the plan of this buffer as it stands."
  (pcase-let* ((`(,key ,number ,_) drover-drafts-terraform--shown)
               (draft (drover-drafts-get key number))
               (inhibit-read-only t)
               (position (point)))
    (when draft
      (erase-buffer)
      (insert (mapconcat (pcase-lambda (`(,label . ,text)) (format "%s: %s\n" label text))
                         (seq-remove (lambda (detail) (member (car detail) '("Plan" "Status")))
                                     (drover-drafts-details draft))
                         "")
              "\n" (drover-drafts-terraform-fontify (plist-get draft :text)) "\n")
      (when-let* ((report (plist-get draft :report)))
        (insert "\nThe end of the log of its apply:\n\n" report "\n"))
      (goto-char (min position (point-max))))))

(defun drover-drafts-terraform-view (key number session)
  "Show the plan NUMBER of KEY, of SESSION, in a buffer of its own."
  (let ((buffer (get-buffer-create (format "*plan #%d: %s*" number
                                           (drover-bound-line (drover-session-display-title session) 40)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'drover-drafts-terraform-mode)
        (drover-drafts-terraform-mode))
      (setq drover-drafts-terraform--shown (list key number session))
      (goto-char (point-min))
      (drover-drafts-terraform--show))
    (pop-to-buffer buffer)))

(defun drover-drafts-terraform--follow (key number)
  "Show anew the plan NUMBER of KEY, any for nil, in the buffers showing it.
On `drover-drafts-changed-hook'."
  (dolist (buffer (buffer-list))
    (when-let* ((shown (buffer-local-value 'drover-drafts-terraform--shown buffer))
                ((equal (car shown) key))
                ((or (null number) (eql number (nth 1 shown)))))
      (with-current-buffer buffer
        (drover-drafts-terraform--show)
        (force-mode-line-update)))))

(add-hook 'drover-drafts-changed-hook #'drover-drafts-terraform--follow)

(provide 'drover-drafts-terraform)
;;; drover-drafts-terraform.el ends here
