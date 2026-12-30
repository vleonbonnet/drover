;;; drover.el --- Manage the sessions of coding agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Maintainer: Valentin Leon <valentin@leon.click>
;; Keywords: tools, llm, convenience
;; Version: 0.2.0
;; Package-Requires: ((emacs "31.1") (magit-section "4.0") (transient "0.13") (opencode "2.2.0") (global-status "0.1.0"))
;; URL: https://github.com/vleonbonnet/drover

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

;; Drover gathers the sessions of every coding agent front end into one
;; place: which ones need you, which run, which finished while you were
;; elsewhere.  Front ends plug in as backends (see `drover-core'):
;; opencode.el, which drover requires, and agent-shell and
;; claude-code-ide, which it does not; each backend is loaded with its
;; package.  The conversations Claude Code and Codex recorded are listed
;; too, closed ones included, from the time drover starts, whether or
;; not a front end is loaded (see `drover-transcript-engines'), and
;; resumed as they open, in claude-code-ide or agent-shell, loaded then
;; if need be.  `drover-attention-mode' shows how many sessions need you in
;; the mode line.  `drover-next' visits open buffers first, then closed
;; sessions.  Each tier visits live caches soonest to expire first,
;; then the others in list order, needing you or idle alike.
;; `drover-list' lists every session in a window, and `drover-list-side'
;; in a sidebar beside your work, both at once if you like, each laid
;; out for its window's width.
;; `drover-prompt-dwim' writes a prompt with context from where you work,
;; for any session or a new one of any engine (see `drover-model'), and
;; `drover-schedule-prompt' sends it later (see `drover-schedule').  Org
;; links of the type agent-session name any session's conversation, and
;; open it again, live or resumed (see `drover-links').
;; `drover-dispatch' is a menu of every command, on sessions and on the
;; prompt you write to an agent; bind it globally, for instance:
;;
;;   (keymap-global-set "C-'" #'drover-dispatch)

;;; Code:

(require 'drover-core)
(require 'drover-ui)
(require 'drover-keys)
(require 'drover-subagent-notice)
(require 'drover-stall)
(require 'drover-failing)

;; Reloaded into an Emacs running an older drover, load its core anew.
(unless (and (boundp 'drover-core-generation) (>= drover-core-generation 1))
  (load "drover-core" nil t))

(with-eval-after-load 'opencode
  (require 'drover-opencode))

(with-eval-after-load 'agent-shell
  (require 'drover-agent-shell))

(with-eval-after-load 'claude-code-ide
  (require 'drover-claude-code-ide))

(add-hook 'drover-start-hook #'drover-subagent-notice-mode)
(add-hook 'drover-start-hook #'drover-stall-mode)
(add-hook 'drover-start-hook #'drover-failing-mode)

(provide 'drover)
;;; drover.el ends here
