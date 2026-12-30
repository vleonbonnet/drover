;;; drover-drafts-terraform-test.el --- Tests for the plans of Terraform the user approves  -*- lexical-binding: t; -*-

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

;; The plans of `drover-drafts-terraform': made by the tool
;; drover-plan-create, read, approved, applied once by the user or the
;; agent, and let go.  A shell script stands in for Terraform, another
;; for pass, on this host alone, what the program keeps under a
;; temporary directory; one test runs the Terraform of this host, when
;; it has one, on a configuration of its built-in provider, which
;; touches nothing.

;;; Code:

(require 'ert)
(require 'drover-test-helpers)
;; Their fixtures: the caller of the tools, and its drafts.
(require 'drover-anvil-test)
(require 'drover-drafts-test)
(require 'drover-drafts-terraform)
(require 'drover-remote-drafts nil t)

(declare-function drover-remote-drafts--wire-draft "drover-remote-drafts" (draft))
(declare-function drover-remote-drafts--decode-draft "drover-remote-drafts" (value offset))
(declare-function drover-remote-drafts--deliver "drover-remote-drafts" (message id finish))

;;;; Fixtures

(defconst drover-drafts-terraform-test-program
  "#!/bin/sh
echo \"$1 word=$TF_VAR_word data=$TF_DATA_DIR $*\" >>calls
case $1 in
plan)
  case $(cat mode) in
  same) exit 0 ;;
  broken) echo 'Error: Reference to undeclared resource' >&2; exit 1 ;;
  esac
  for argument; do
    case $argument in -out=*) cp saved \"${argument#-out=}\" ;; esac
  done
  exit 2 ;;
show)
  if [ \"$2\" = -json ]; then cat shown.json; else cat shown.txt; fi ;;
apply)
  case $(cat mode) in
  failing) printf 'phone.x: Creating...\\n\\nError: Saved plan is stale\\n\\nThe state was changed.\\n'; exit 1 ;;
  held) while [ ! -f release ]; do sleep 0.1; done ;;
  esac
  printf 'phone.x: Creating...\\n\\nApply complete! Resources: 1 added, 0 changed, 1 destroyed.\\n' ;;
esac
"
  "A program standing in for Terraform, in its configuration's directory.
The file mode there says what it does; calls tells its calls.")

(defconst drover-drafts-terraform-test-shown
  "
Terraform will perform the following actions:

  # terraform_data.phone[\"ruby\"] must be replaced
-/+ resource \"terraform_data\" \"phone\" {
      ~ id = \"1\" -> (known after apply)
    }

Plan: 1 to add, 0 to change, 1 to destroy.
"
  "What Terraform shows of the plan of the tests.")

(defconst drover-drafts-terraform-test-configuration
  "# resource \"terraform_data\" \"phone\" { provisioner \"none\" {
locals { brace = \"}\" }
resource \"terraform_data\" \"phone\" {
  for_each = toset([\"ruby\"])
  triggers = { word = \"${var.word == \"}\" ? \"{\" : \"x\"}\" }

  provisioner \"local-exec\" {
    # one } too many
    interpreter = [\"bash\", \"-c\"]
    command     = <<-EOT
      echo \"}\" ${each.key}
    EOT
  }
  provisioner \"local-exec\" {
    when    = destroy
    command = \"echo gone ${self.id}\"
  }
}
resource \"terraform_data\" \"quiet\" { input = 1 }
"
  "The configuration the plan of the tests holds.")

(defun drover-drafts-terraform-test-bytes (number count)
  "Return NUMBER as COUNT bytes, the least first."
  (apply #'unibyte-string (mapcar (lambda (index) (logand 255 (ash number (* -8 index))))
                                  (number-sequence 0 (1- count)))))

(defun drover-drafts-terraform-test-zip (entries)
  "Return a zip of ENTRIES, (NAME . TEXT) each, not compressed."
  (let ((body "") (directory ""))
    (pcase-dolist (`(,name . ,text) entries)
      (let* ((data (encode-coding-string text 'utf-8))
             (size (drover-drafts-terraform-test-bytes (length data) 4))
             (common (concat (make-string 8 0) (make-string 4 0) size size
                             (drover-drafts-terraform-test-bytes (length name) 2) (make-string 2 0)))
             (offset (length body)))
        (setq body (concat body "PK\3\4" (make-string 2 0) common name data))
        (setq directory (concat directory "PK\1\2" (make-string 4 0) common (make-string 10 0)
                                (drover-drafts-terraform-test-bytes offset 4) name))))
    (concat body directory "PK\5\6" (make-string 4 0)
            (drover-drafts-terraform-test-bytes (length entries) 2)
            (drover-drafts-terraform-test-bytes (length entries) 2)
            (drover-drafts-terraform-test-bytes (length directory) 4)
            (drover-drafts-terraform-test-bytes (length body) 4) (make-string 2 0))))

(defun drover-drafts-terraform-test-json ()
  "Return what the program tells of the plan of the tests, as JSON."
  (json-serialize
   '((resource_changes . [((address . "terraform_data.phone[\"ruby\"]") (type . "terraform_data") (name . "phone")
                           (change . ((actions . ["delete" "create"]))))
                          ((address . "terraform_data.quiet") (type . "terraform_data") (name . "quiet")
                           (change . ((actions . ["no-op"]))))])
     (configuration
      . ((root_module
          . ((resources . [((type . "terraform_data") (name . "phone")
                            (provisioners . [((type . "local-exec")
                                              (expressions . ((command . ((references . ["each.key"]))))))
                                             ((type . "local-exec")
                                              (expressions . ((command . ((references . ["self.id"]))))))]))]))))))))

(defun drover-drafts-terraform-test-write (directory name text &optional executable)
  "Write TEXT as the file NAME of DIRECTORY, EXECUTABLE when non-nil."
  (let ((file (expand-file-name name directory))
        (coding-system-for-write (if (multibyte-string-p text) 'utf-8-unix 'no-conversion)))
    (write-region text nil file nil 'silent)
    (when executable
      (set-file-modes file #o755))
    file))

(defvar drover-drafts-terraform-test-infra nil
  "The directory of the configuration of a test.")

(defmacro drover-drafts-terraform-test-with (&rest body)
  "Run BODY as `drover-drafts-test-with' does, with stand-ins for Terraform and pass.
`drover-drafts-terraform-test-infra' is a configuration's directory."
  (declare (indent 0) (debug t))
  `(drover-drafts-test-with
     (let* ((root (expand-file-name "terraform-test/" drover-state-directory))
            (programs (expand-file-name "bin/" root))
            (drover-drafts-terraform-test-infra (directory-file-name (expand-file-name "infra" root)))
            (exec-path (cons programs exec-path))
            (process-environment
             (append (list (concat "PATH=" programs path-separator (getenv "PATH"))
                           (concat "XDG_STATE_HOME=" (expand-file-name "state" root)))
                     process-environment))
            (drover-drafts-terraform--timer nil)
            (drover-drafts-terraform--watched (make-hash-table :test #'equal))
            (inhibit-message t))
       (skip-unless (or drover-command-shell (executable-find "sh")))
       (make-directory programs t)
       (make-directory drover-drafts-terraform-test-infra t)
       (drover-drafts-terraform-test-write programs "terraform" drover-drafts-terraform-test-program t)
       (drover-drafts-terraform-test-write
        programs "pass" "#!/bin/sh\n[ \"$2\" = aiur/word ] || exit 1\nprintf 'it'\\''s $HOME \"here\"\\nuser: x\\n'\n" t)
       (pcase-dolist (`(,name . ,text)
                      `(("mode" . "changes") ("shown.txt" . ,drover-drafts-terraform-test-shown)
                        ("shown.json" . ,(drover-drafts-terraform-test-json))
                        ("saved" . ,(drover-drafts-terraform-test-zip
                                     `(("tfplan" . "x")
                                       ("tfconfig/m-/main.tf" . ,drover-drafts-terraform-test-configuration))))))
         (drover-drafts-terraform-test-write drover-drafts-terraform-test-infra name text))
       (unwind-protect
           (progn ,@body)
         (when (timerp drover-drafts-terraform--timer)
           (cancel-timer drover-drafts-terraform--timer))
         (drover-test-wait-commands 20)))))

(defun drover-drafts-terraform-test-mode (mode)
  "Have the program standing in for Terraform do as MODE says."
  (drover-drafts-terraform-test-write drover-drafts-terraform-test-infra "mode" mode))

(defun drover-drafts-terraform-test-calls ()
  "Return the calls of the program standing in for Terraform, oldest first."
  (split-string (drover-drafts-terraform--read (expand-file-name "calls" drover-drafts-terraform-test-infra)) "\n" t))

(defun drover-drafts-terraform-test-runs ()
  "Return the directories of the runs the host keeps."
  (let ((root (expand-file-name "drover/terraform/" (getenv "XDG_STATE_HOME"))))
    (and (file-directory-p root) (directory-files root t "\\`[^.]"))))

(defun drover-drafts-terraform-test-answer (function &rest arguments)
  "Return the answer of FUNCTION, a tool, given ARGUMENTS, its job waited for.
That is an alist, or the text of its refusal."
  (condition-case err
      (let ((answer (drover-anvil-test-json (apply function arguments)))
            (deadline (+ (float-time) 60)))
        (while (and (alist-get 'pending answer) (< (float-time) deadline))
          (accept-process-output nil 0.05)
          (setq answer (drover-anvil-test-json (drover-anvil--tool-job (alist-get 'job answer)))))
        answer)
    ;; As anvil-server names it once loaded, by another test maybe.
    ((drover-anvil-refused anvil-server-tool-error) (cadr err))))

(defun drover-drafts-terraform-test-plan (&rest arguments)
  "Return the answer of drover-plan-create for the configuration of the test.
ARGUMENTS follow its directory."
  (apply #'drover-drafts-terraform-test-answer #'drover-anvil--tool-plan-create
         drover-drafts-terraform-test-infra arguments))

(defun drover-drafts-terraform-test-wait (predicate)
  "Return what PREDICATE returns once non-nil, within a minute."
  (let ((deadline (+ (float-time) 60)) value)
    (while (and (not (setq value (funcall predicate))) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    value))

(defun drover-drafts-terraform-test-status (number)
  "Return the status of the plan NUMBER of the session me."
  (plist-get (drover-drafts-get (drover-drafts-test-me) number) :status))

;;;; What a plan is made with

(ert-deftest drover-drafts-terraform-test-where ()
  "Where a plan is made, and with what, is checked: nothing that applies, nor an option of ssh."
  (cl-flet ((check (&rest given)
              (drover-drafts-terraform-check-to given temporary-file-directory))
            (refused (regexp &rest given)
              (should (string-match-p regexp (cadr (should-error (drover-drafts-terraform-check-to
                                                                  given temporary-file-directory)))))))
    (should (equal (check :directory "~/infra" :host "citadel" :arguments '("--target=nomad_job.dns" "-destroy")
                          :environment '("TF_DATA_DIR=/tmp/a=b") :secrets '("TF_VAR_x=aiur/x") :program "/tmp/now/terraform")
                   '(:directory "~/infra" :host "citadel" :program "/tmp/now/terraform"
                                :arguments ("-target=nomad_job.dns" "-destroy")
                                :environment (("TF_DATA_DIR" . "/tmp/a=b")) :secrets (("TF_VAR_x" . "aiur/x")))))
    (should-not (plist-get (check :directory "." :host drover-host) :host))
    (should (equal (plist-get (check :directory ".") :program) "terraform"))
    (refused "No such directory" :directory "nowhere-at-all")
    (refused "named whole" :directory "infra" :host "citadel")
    (refused "name of a host" :directory "/srv" :host "-oProxyCommand=x")
    (refused "terraform or tofu" :directory "." :program "/bin/rm")
    (refused "named whole" :directory "." :program "bin/terraform")
    (dolist (argument '("-auto-approve" "-out=/tmp/x" "-state=x" "-json" "target=x" "nomad_job.dns" "-chdir=/srv"))
      (refused "no argument drover gives" :directory "." :arguments (list argument)))
    (refused "after an equal sign" :directory "." :arguments '("-target"))
    (refused "NAME=VALUE" :directory "." :environment '("nothing"))
    (refused "not the agent.s" :directory "." :environment '("TF_CLI_ARGS_apply=-auto-approve"))
    (refused "no entry of pass" :directory "." :secrets '("X=../x"))
    (refused "both" :directory "." :environment '("X=1") :secrets '("X=a/b"))
    (refused "control character" :directory "." :environment '("X=1\n2"))))

(ert-deftest drover-drafts-terraform-test-provisioners ()
  "The provisioners of a configuration are read as written, whatever braces their text holds."
  (let* ((found (drover-drafts-terraform--provisioners drover-drafts-terraform-test-configuration))
         (blocks (alist-get "terraform_data.phone" found nil nil #'equal)))
    (should (length= found 1))
    (should (equal (mapcar (lambda (block) (and (plist-get block :destroys) t)) blocks) '(nil t)))
    (should (equal (plist-get (car blocks) :text)
                   "provisioner \"local-exec\" {
  # one } too many
  interpreter = [\"bash\", \"-c\"]
  command     = <<-EOT
    echo \"}\" ${each.key}
  EOT
}")))
  (should (equal (plist-get (cadr (assoc "a.b" (drover-drafts-terraform--provisioners
                                                "resource \"a\" \"b\" { provisioner \"local-exec\" { command = \"x\" } }")))
                            :text)
                 "provisioner \"local-exec\" { command = \"x\" }"))
  (should-error (drover-drafts-terraform--provisioners "resource \"a\" \"b\" { x = \"")))

(ert-deftest drover-drafts-terraform-test-modules ()
  "A resource of a module is found in the configuration by its module's path."
  (should (equal (drover-drafts-terraform--module nil) ""))
  (should (equal (drover-drafts-terraform--module "module.a[\"x.]module.y\"].module.b[0]") "a.b")))

;;;; Made, approved and applied

(ert-deftest drover-drafts-terraform-test-agent-applies ()
  "A plan shows whole, with what its provisioners run, and is applied once the user approved it, once."
  (drover-drafts-terraform-test-with
    (let ((answer (drover-drafts-terraform-test-plan nil ["-target=terraform_data.phone"] ["TF_DATA_DIR=data"]
                                                     ["TF_VAR_word=aiur/word"]))
          (key (drover-drafts-test-me)))
      (should (equal (alist-get 'number answer) 1))
      (should (equal (alist-get 'kind answer) "terraform"))
      (should (equal (alist-get 'secrets (alist-get 'to answer)) '("TF_VAR_word=aiur/word")))
      (should (string-match-p "write nothing of its text" (alist-get 'note answer)))
      (let ((text (alist-get 'text answer)))
        (should (string-prefix-p "Plan: 1 to add, 0 to change, 1 to destroy.\nDestroys and makes again: terraform_data.phone[\"ruby\"].\nRuns commands of: terraform_data.phone[\"ruby\"].  They follow the plan.\n\nTerraform will perform"
                                 text))
        ;; Both provisioners: the resource is destroyed, then made.
        (should (string-search "\n\n  # terraform_data.phone[\"ruby\"]\n  provisioner \"local-exec\" {\n" text))
        (should (string-search "      echo \"}\" ${each.key}\n" text))
        (should (string-search "echo gone ${self.id}" text)))
      ;; Planned with its variables, the secret read from pass and written nowhere.
      (should (string-match-p "\\`plan word=it's \\$HOME \"here\" data=data plan .* -target=terraform_data.phone "
                              (car (drover-drafts-terraform-test-calls))))
      (should-not (string-search "it's $HOME" (drover-drafts-terraform--read (drover-drafts-file))))
      (should-not (directory-files (expand-file-name "drafts/terraform/" drover-state-directory) nil "\\`run-"))
      (let ((run (car (drover-drafts-terraform-test-runs))))
        (should (equal (directory-files run nil "\\`[^.]") '("plan")))
        (unless (eq system-type 'windows-nt)
          (should (equal (file-modes run) #o700))
          (should (equal (file-modes (expand-file-name "plan" run)) #o600))))
      ;; Not approved: refused.  Go ahead and send do not approve it.
      (should (string-match-p "begins with apply #1" (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 1)))
      (should-not (drover-note-user-prompt key "go ahead" (+ (float-time) 1)))
      (should (equal (drover-note-user-prompt key "send #1" (+ (float-time) 1)) '(:approved nil :nearly (1) :plans (1))))
      (should (equal (drover-note-user-prompt key "apply #1, but not the phone" (+ (float-time) 1))
                     '(:approved nil :nearly (1) :plans (1))))
      (should (equal (drover-note-user-prompt key "apply #1" (+ (float-time) 1)) '(:approved (1) :nearly nil :plans (1))))
      (let ((applied (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 1)))
        (should (equal (alist-get 'outcome applied) "applied"))
        (should (equal (alist-get 'result applied) "Apply complete! Resources: 1 added, 0 changed, 1 destroyed."))
        (should (string-search "phone.x: Creating" (alist-get 'log applied)))
        (should-not (alist-get 'text applied)))
      ;; Applied that very file, with the secret read again; the file gone.
      (should (string-match-p "\\`apply word=it's .*/plan\\'" (car (last (drover-drafts-terraform-test-calls)))))
      (should-not (file-exists-p (expand-file-name "plan" (car (drover-drafts-terraform-test-runs)))))
      ;; Once.
      (should (string-match-p "was applied" (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 1)))
      (should-not (seq-some (lambda (text) (string-match-p "was applied" text)) (drover-drafts-test-notices))))))

(ert-deftest drover-drafts-terraform-test-applied-once-by-its-host ()
  "The host itself applies a plan once, and one whose file is the one shown."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan)
    (drover-drafts-terraform-test-plan)
    (let* ((key (drover-drafts-test-me))
           (one (drover-drafts-get key 1))
           (outcomes nil)
           (note (lambda (outcome) (push outcome outcomes))))
      (drover-drafts-terraform-apply one note)
      (should (drover-drafts-terraform-test-wait (lambda () outcomes)))
      (drover-drafts-terraform-apply one note)
      (should (drover-drafts-terraform-test-wait (lambda () (cdr outcomes))))
      (should (length= (seq-filter (lambda (call) (string-prefix-p "apply" call)) (drover-drafts-terraform-test-calls)) 1))
      ;; Its file written over since: spent, never applied.
      (let ((two (drover-drafts-get key 2)))
        (drover-drafts-terraform-test-write
         (expand-file-name (concat "drover/terraform/" (plist-get (plist-get two :plan) :run)) (getenv "XDG_STATE_HOME"))
         "plan" "another plan")
        (drover-drafts-approve key 2 t)
        (should (string-match-p "changed since the plan was shown"
                                (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 2)))
        (should (eq (drover-drafts-terraform-test-status 2) 'failed))
        (should-error (drover-drafts-approve key 2 t))))))

(ert-deftest drover-drafts-terraform-test-user-applies ()
  "The user applies a plan at once, the session told; one that failed is spent."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan)
    (let ((key (drover-drafts-test-me))
          (started nil))
      (drover-drafts-terraform-test-mode "failing")
      (drover-drafts-act key 1 "send" nil (lambda (draft) (setq started draft)))
      ;; Answered as it starts: an apply may take long.
      (should (eq (plist-get started :status) 'sending))
      (should (drover-drafts-terraform-test-wait
               (lambda () (eq (drover-drafts-terraform-test-status 1) 'failed))))
      (let ((draft (drover-drafts-get key 1)))
        (should (string-prefix-p "Error: Saved plan is stale The state was changed; make another plan" (plist-get draft :error)))
        (should (string-search "phone.x: Creating" (plist-get draft :report))))
      (should (seq-some (lambda (text) (string-match-p "Plan #1 did not apply: Error: Saved plan is stale" text))
                        (drover-drafts-test-notices)))
      (should (string-match-p "a plan is applied once" (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 1)))
      ;; Another, which goes well.
      (drover-drafts-terraform-test-mode "changes")
      (drover-drafts-terraform-test-plan)
      (drover-drafts-act key 2 "send" nil #'ignore)
      (should (drover-drafts-terraform-test-wait (lambda () (eq (drover-drafts-terraform-test-status 2) 'sent))))
      (should (seq-some (lambda (text) (string-match-p "Plan #2 was applied: Apply complete!" text))
                        (drover-drafts-test-notices))))))

(ert-deftest drover-drafts-terraform-test-followed-after-a-restart ()
  "An apply outlives Emacs: started before it stopped, its end is told after."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan)
    (drover-drafts-terraform-test-mode "held")
    (let ((key (drover-drafts-test-me)))
      ;; Started as another Emacs did, which then stopped.
      (drover-drafts--put key 1 :status 'sending)
      (drover-drafts--save)
      (cl-letf (((symbol-function 'drover-drafts-terraform-watch) (lambda (_draft callback &optional _) (funcall callback t))))
        (let ((started nil))
          (drover-drafts-terraform-apply (drover-drafts-get key 1) (lambda (_) (setq started t)))
          (should (drover-drafts-terraform-test-wait (lambda () started)))))
      (setq drover-drafts--table nil)
      ;; Never approved again: it may not start twice.
      (should (eq (drover-drafts-terraform-test-status 1) 'sending))
      ;; Its agent, asking again, waits for its end.
      (should (alist-get 'pending (drover-anvil-test-json (drover-anvil--tool-draft-send 1))))
      (drover-drafts-terraform-test-write drover-drafts-terraform-test-infra "release" "")
      (should (drover-drafts-terraform-test-wait (lambda () (eq (drover-drafts-terraform-test-status 1) 'sent))))
      (should (seq-some (lambda (text) (string-match-p "Plan #1 was applied" text)) (drover-drafts-test-notices))))))

(ert-deftest drover-drafts-terraform-test-host-lost ()
  "A host not reached is asked again, its apply neither ended nor started anew."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan)
    (let* ((draft (drover-drafts-get (drover-drafts-test-me) 1))
           (answers (list '(:exit 255 :errors "ssh: connect to host citadel: timed out")
                          '(:failure "no answer in 90 seconds")
                          "running\n" "ended 0\nApply complete! Resources: 0 added, 0 changed, 0 destroyed."))
           (delays nil)
           (outcome nil))
      (cl-letf (((symbol-function 'drover-drafts-terraform--run)
                 (lambda (_command _arguments _to _seconds callback)
                   (let ((answer (pop answers)))
                     (if (consp answer) (funcall callback answer drover-state-directory)
                       (drover-drafts-terraform-test-write drover-state-directory "told" answer)
                       (funcall callback '(:exit 0) drover-state-directory)))))
                ((symbol-function 'run-at-time)
                 (lambda (seconds _repeat function) (push seconds delays) (funcall function))))
        (drover-drafts-terraform-watch draft (lambda (result) (setq outcome result))))
      (should (equal (plist-get outcome :label) "Apply complete! Resources: 0 added, 0 changed, 0 destroyed."))
      (should (length= delays 3))
      (should-not (gethash (plist-get (plist-get draft :plan) :run) drover-drafts-terraform--watched)))))

;;;; What makes no plan

(ert-deftest drover-drafts-terraform-test-no-plan ()
  "Nothing to change, a configuration that fails and a secret pass lacks make no draft, and leave nothing."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-mode "same")
    (should (string-match-p "No changes" (drover-drafts-terraform-test-plan)))
    (drover-drafts-terraform-test-mode "broken")
    (should (string-match-p "undeclared resource" (drover-drafts-terraform-test-plan)))
    (drover-drafts-terraform-test-mode "changes")
    (should (string-match-p "pass shows no entry aiur/none" (drover-drafts-terraform-test-plan nil nil nil ["X=aiur/none"])))
    (let ((drover-drafts-text-limits '((terraform . 40))))
      (should (string-match-p "never a part of a plan" (drover-drafts-terraform-test-plan))))
    (should (drover-drafts-terraform-test-wait (lambda () (null (drover-drafts-terraform-test-runs)))))
    (should-not (drover-drafts--list (drover-drafts-test-me)))
    (should (string-match-p "drover-plan-create" (drover-drafts-test-refusal #'drover-anvil--tool-draft-create "terraform" "x")))))

(ert-deftest drover-drafts-terraform-test-configuration-unread ()
  "A provisioner whose configuration does not read is told by what is known of it."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-write drover-drafts-terraform-test-infra "saved" "no zip")
    (let ((text (alist-get 'text (drover-drafts-terraform-test-plan))))
      (should (string-search "command = built from each.key" text))
      (should (string-search "its configuration was not read" text)))))

;;;; Who changes a plan, and how long it stays

(ert-deftest drover-drafts-terraform-test-never-changed ()
  "Neither the agent nor the user changes a plan."
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan)
    (let ((key (drover-drafts-test-me)))
      (should (string-match-p "make another" (drover-drafts-test-refusal #'drover-anvil--tool-draft-update 1 "Plan: 0")))
      (should-error (drover-drafts-edit-text key 1 "Plan: 0"))
      (should-error (drover-drafts-edit-to key 1 '(:channel "C1")))
      ;; Shown to read, its keys applying it.
      (save-window-excursion
        (drover-drafts-terraform-view key 1 (drover-index-session '(fake . "me")))
        (should buffer-read-only)
        (should (string-search "Destroys and makes again" (buffer-string)))
        (should (string-search "approve" (drover-drafts-terraform--header)))
        (goto-char (point-min))
        (search-forward "  # terraform_data.phone")
        (should (eq (get-text-property (match-beginning 0) 'face) 'bold))
        (drover-drafts-approve-toggle)
        (should (string-search "approved" (drover-drafts-terraform--header)))
        ;; Applied after asking alone.
        (cl-letf (((symbol-function 'y-or-n-p) #'ignore))
          (drover-drafts-send-now))
        (should (eq (drover-drafts-terraform-test-status 1) 'approved))
        (kill-buffer)))))

(ert-deftest drover-drafts-terraform-test-let-go ()
  "A plan discarded, or left waiting too long, or whose session is deleted, leaves no file."
  (drover-drafts-terraform-test-with
    (let ((key (drover-drafts-test-me))
          (gone (lambda () (null (drover-drafts-terraform-test-runs)))))
      (drover-drafts-terraform-test-plan)
      (should (equal (alist-get 'status (drover-anvil-test-json (drover-anvil--tool-draft-discard 1))) "discarded"))
      (should (drover-drafts-terraform-test-wait gone))
      (drover-drafts-terraform-test-plan)
      (should (timerp drover-drafts-terraform--timer))
      (drover-drafts-terraform-expire)
      (should (eq (drover-drafts-terraform-test-status 2) 'draft))
      (drover-drafts--put key 2 :created (- (float-time) (* 8 86400)))
      (drover-drafts-terraform-expire)
      (should (eq (drover-drafts-terraform-test-status 2) 'discarded))
      (should (seq-some (lambda (text) (string-match-p "Drover discarded plan #2: it waited 7 days" text))
                        (drover-drafts-test-notices)))
      (should (drover-drafts-terraform-test-wait gone))
      (drover-drafts-terraform-test-plan)
      (drover-drafts--conversation-deleted key)
      (should (drover-drafts-terraform-test-wait gone)))))

;;;; Another host's

(ert-deftest drover-drafts-terraform-test-travels ()
  "A plan travels whole to another host, which can have none delivered; one long over, by its head."
  (skip-unless (featurep 'drover-remote-drafts))
  (drover-drafts-terraform-test-with
    (drover-drafts-terraform-test-plan nil ["-destroy"] ["A=1"] ["TF_VAR_word=aiur/word"])
    (let* ((key (drover-drafts-test-me))
           (travel (lambda (draft)
                     (drover-remote-drafts--decode-draft
                      (json-parse-string (json-serialize (drover-remote-drafts--wire-draft draft))
                                         :object-type 'plist)
                      0)))
           (draft (drover-drafts-get key 1))
           (there (funcall travel draft)))
      (dolist (field '(:id :kind :to :text :status :origin))
        (should (equal (plist-get there field) (plist-get draft field))))
      ;; What applies it stays with its owner.
      (should-not (plist-get there :plan))
      (let ((long (string-join (make-list 9000 "+ x") "\n")))
        (should (equal (plist-get (funcall travel (plist-put (copy-sequence draft) :text long)) :text) long)))
      (should (equal (plist-get (funcall travel (plist-put (plist-put (copy-sequence draft) :status 'sent) :updated 0)) :text)
                     (drover-drafts-plan-head (plist-get draft :text))))
      (let ((answer nil))
        (drover-remote-drafts--deliver
         (list :kd "terraform" :to '(:d "/srv") :x "Plan") "id-1" (lambda (outcome) (setq answer outcome)))
        (should (plist-get answer :failure))))))

;;;; The Terraform of this host

(ert-deftest drover-drafts-terraform-test-real ()
  "Terraform itself plans, shows, applies and refuses a stale plan as drover expects."
  :tags '(external)
  (let ((terraform (executable-find "terraform")))
    (skip-unless terraform)
    (drover-drafts-terraform-test-with
      (drover-drafts-terraform-test-write
       drover-drafts-terraform-test-infra "main.tf"
       "variable \"word\" {}
module \"inner\" {
  source = \"./inner\"
  word   = var.word
}
")
      (make-directory (expand-file-name "inner" drover-drafts-terraform-test-infra))
      (drover-drafts-terraform-test-write
       (expand-file-name "inner" drover-drafts-terraform-test-infra) "main.tf"
       "variable \"word\" {}
resource \"terraform_data\" \"it\" {
  for_each         = toset([\"a b\"])
  triggers_replace = var.word
  provisioner \"local-exec\" { command = \"echo made ${each.key}\" }
}
")
      (let ((default-directory (file-name-as-directory drover-drafts-terraform-test-infra)))
        (skip-unless (zerop (call-process terraform nil nil nil "init" "-input=false"))))
      (cl-flet ((plan (word)
                  (drover-drafts-terraform-test-plan nil (vector (concat "-var=word=" word)) nil nil terraform)))
        (let ((text (alist-get 'text (plan "one"))))
          (should (string-prefix-p "Plan: 1 to add, 0 to change, 0 to destroy.\nRuns commands of: module.inner.terraform_data.it[\"a b\"]."
                                   text))
          (should (string-search "provisioner \"local-exec\" { command = \"echo made ${each.key}\" }" text)))
        (plan "two")
        (let ((key (drover-drafts-test-me)))
          (drover-drafts-approve key 1 t)
          (drover-drafts-approve key 2 t))
        (let ((applied (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 1)))
          (should (equal (alist-get 'result applied) "Apply complete! Resources: 1 added, 0 changed, 0 destroyed."))
          (should (string-search "made a b" (alist-get 'log applied))))
        (should (string-match-p "Saved plan is stale" (drover-drafts-terraform-test-answer #'drover-anvil--tool-draft-send 2)))
        (should (string-match-p "No changes" (plan "one")))))))

(provide 'drover-drafts-terraform-test)
;;; drover-drafts-terraform-test.el ends here
