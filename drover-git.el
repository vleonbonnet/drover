;;; drover-git.el --- What the Git files of a directory tell  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, vc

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

;; The branch of a directory and the default one of its repository, read
;; from Git's files, never waiting for a Git process.  Two Emacs read
;; them with this file: the user's, for a directory it reads fast, and a
;; batch Emacs that runs `drover-git-batch', for one on a network share
;; (see `drover-git-branch').  So it needs nothing of drover's.

;;; Code:

(require 'seq)
(require 'subr-x)

(defun drover--native-file-name (file)
  "Return FILE as Emacs names it on this system.
On Windows, MSYS's /c/... is c:/..., as MSYS2's Git writes the files
naming a linked worktree's Git directory."
  (if (and (eq system-type 'windows-nt)
           (string-match "\\`/\\([a-zA-Z]\\)\\(/\\|\\'\\)" file))
      (concat (match-string 1 file) ":/" (substring file (match-end 0)))
    file))

(defun drover--git-directory (directory)
  "Return the Git directory of the worktree of DIRECTORY, or nil outside Git."
  (when-let* ((root (locate-dominating-file directory ".git"))
              (dotgit (expand-file-name ".git" root)))
    (if (file-directory-p dotgit)
        dotgit
      ;; A linked worktree's .git file names its Git directory.
      (with-temp-buffer
        (insert-file-contents dotgit)
        (when (re-search-forward "^gitdir: *\\(.+?\\) *$" nil t)
          (expand-file-name (drover--native-file-name (match-string 1)) root))))))

(defun drover--git-head (directory)
  "Return the file name of the HEAD of the worktree of DIRECTORY, or nil.
Nil outside Git."
  (when-let* ((gitdir (drover--git-directory directory)))
    (expand-file-name "HEAD" gitdir)))

(defun drover--read-git-head (head)
  "Return the branch HEAD, a file, names, or a short commit when detached, or nil."
  (when (file-readable-p head)
    (with-temp-buffer
      (insert-file-contents head)
      (cond ((looking-at "ref: refs/heads/\\(.+?\\) *$") (match-string 1))
            ((looking-at "[0-9a-f]\\{7\\}") (match-string 0))))))

(defun drover--git-head-status (head)
  "Return what tells whether HEAD, a file, changed: its time, size and inode.
Nil when it cannot be read.  Git writes HEAD anew through a lock file
renamed over it, so a checkout changes at least its inode."
  (when-let* ((attributes (file-attributes head)))
    (list (file-attribute-modification-time attributes)
          (file-attribute-size attributes)
          (file-attribute-inode-number attributes))))

(defun drover--read-git-default-branch (directory)
  "Return the default branch of the repository of DIRECTORY, or nil when unknown.
It is the branch the HEAD of the remote origin names, else that of
another remote, as cloning or `git remote set-head' records it in the
common Git directory, which linked worktrees share."
  (when-let* ((gitdir (drover--git-directory directory))
              (common (let ((file (expand-file-name "commondir" gitdir)))
                        (if (file-readable-p file)
                            (with-temp-buffer
                              (insert-file-contents file)
                              (expand-file-name (drover--native-file-name (string-trim (buffer-string)))
                                                gitdir))
                          gitdir)))
              (remotes (expand-file-name "refs/remotes" common))
              ((file-directory-p remotes)))
    (seq-some (lambda (remote)
                (let ((head (expand-file-name "HEAD" (expand-file-name remote remotes))))
                  (when (file-readable-p head)
                    (with-temp-buffer
                      (insert-file-contents head)
                      (and (looking-at "ref: refs/remotes/[^/\n]+/\\(.+?\\) *$")
                           (match-string 1))))))
              (cons "origin" (remove "origin" (directory-files remotes nil "\\`[^.]"))))))

(defun drover-git-read (directory)
  "Return what the Git files of DIRECTORY tell, a plist, or nil outside Git.
Its members are :branch, or a short commit when detached; :head, the
file name of the HEAD of its worktree; :status, that file's (see
`drover--git-head-status'); and :default, the default branch."
  (when-let* (((file-directory-p directory))
              (head (ignore-errors (drover--git-head directory))))
    (let ((status (drover--git-head-status head)))
      (list :branch (and status (ignore-errors (drover--read-git-head head)))
            :head head
            :status status
            :default (ignore-errors (drover--read-git-default-branch directory))))))

(defun drover-git-batch-argument (directories)
  "Return the argument asking `drover-git-batch' for DIRECTORIES, one ASCII line."
  (let ((print-escape-newlines t)
        (print-escape-multibyte t)
        (print-escape-nonascii t)
        (print-length nil)
        (print-level nil))
    (prin1-to-string (cons (or file-name-coding-system default-file-name-coding-system)
                           (mapcar #'substring-no-properties directories)))))

(defun drover-git-batch ()
  "Print what `drover-git-read' reads of the directories the command line names.
For a batch Emacs: its argument is that of `drover-git-batch-argument',
and it prints a line for each directory, (DIRECTORY . READ)."
  (pcase-let ((`(,coding . ,directories) (car (read-from-string (pop command-line-args-left))))
              (print-escape-newlines t)
              (print-escape-multibyte t)
              (print-escape-nonascii t))
    (setq file-name-coding-system coding)
    (dolist (directory directories)
      (prin1 (cons directory (drover-git-read directory)))
      (terpri))))

(defun drover-git-batch-results (output)
  "Return the alist of directories to what was read that OUTPUT tells.
OUTPUT is what `drover-git-batch' printed; a line that does not read is
left out."
  (seq-keep (lambda (line)
              (let ((result (ignore-errors (car (read-from-string line)))))
                (and (stringp (car-safe result)) (plistp (cdr result)) result)))
            (split-string output "\n" t "[ \t\r]+")))

(provide 'drover-git)
;;; drover-git.el ends here
