;;; drover-desktop.el --- Keep the lists beside your work  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: tools, llm, convenience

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

;; What outlives an Emacs session of the windows of drover's lists, and
;; the room those beside your work take.
;;
;; `desktop-save-mode' keeps the windows of each frame, but restores
;; those alone whose buffers exist again: it deletes the others.  The
;; list of `drover-list', the sidebar and the side list of items have it
;; keep them (`desktop-save-buffer'), and `drover-desktop-restore' makes
;; them again, empty, before it restores the windows.  The side windows
;; get their exact widths back as it ends, and all are drawn once Emacs
;; is idle: starting drover then holds nothing back.
;;
;; `drover-main-width' tells how wide the window you work in is beside
;; both side lists, whether they show or not: a terminal keeping the
;; width it starts with then fits beside them.

;;; Code:

(require 'seq)
(require 'drover-core)
(require 'drover-list)
(require 'drover-items)

(defvar desktop-buffer-mode-handlers)

(defconst drover-desktop--delay 0.5
  "Seconds Emacs is idle before the lists restored are drawn.")

(defvar drover-desktop--timer nil
  "Timer drawing the lists restored, or nil.")

;;;###autoload
(with-eval-after-load 'desktop
  (dolist (mode '(drover-list-mode drover-list-sidebar-mode drover-items-mode))
    (setf (alist-get mode desktop-buffer-mode-handlers) #'drover-desktop-restore)))

;;;###autoload
(defun drover-desktop-restore (_file name _misc)
  "Return the list of drover whose buffer was named NAME, made anew, empty.
Nil for a buffer of another name.  For `desktop-buffer-mode-handlers':
the windows desktop restores next show it, and it is drawn there once
Emacs is idle (see `drover-desktop--draw')."
  (when-let* ((buffer (cond ((equal name drover-list-sidebar-buffer-name) (drover-list--buffer t))
                            ((equal name drover-list-buffer-name) (drover-list--buffer))
                            ((equal name drover-items-buffer-name) (drover-items--buffer t)))))
    (add-hook 'desktop-after-read-hook #'drover-desktop--settle)
    (unless (timerp drover-desktop--timer)
      (setq drover-desktop--timer
            (run-with-idle-timer drover-desktop--delay nil #'drover-desktop--draw)))
    buffer))

(defun drover-desktop--settle ()
  "Give the side lists restored whole columns, and have them keep their widths.
Emacs restores windows by columns, and the last one takes the pixels the
frame has beyond them, which the main window had: a terminal sized for
that window would then lose a column.  For `desktop-after-read-hook', so
that it is done before anything restored measures the frame."
  (remove-hook 'desktop-after-read-hook #'drover-desktop--settle)
  (drover-with-reporting "restored lists"
    (dolist (frame (frame-list))
      (let ((windows (delq nil (list (drover-list--side-window frame) (drover-items--side-window frame))))
            ;; Else Emacs rounds what it resizes by to columns.
            (window-resize-pixelwise t))
        ;; Their widths kept first, what one gives goes to the main window alone.
        (mapc #'drover-list--set-up-side-window windows)
        (dolist (window windows)
          (let ((extra (% (window-pixel-width window) (frame-char-width frame))))
            (when (and (memq (window-parameter window 'window-side) '(left right)) (> extra 0))
              (window-resize window (- extra) t window t)
              (window-preserve-size window t t))))))))

(defun drover-desktop--draw ()
  "Start drover and draw the lists that the windows restored show.
Each as showing it does, in the window it has: desktop keeps neither all
the settings of a side window nor what the list follows."
  (drover-with-reporting "restored lists"
    (setq drover-desktop--timer nil)
    (dolist (frame (frame-list))
      (when (frame-live-p frame)
        (let ((sidebar (drover-list--side-window frame))
              (items (drover-items--side-window frame))
              (lists (when-let* ((buffer (get-buffer drover-list-buffer-name)))
                       (get-buffer-window-list buffer 'nomini frame))))
          (when (or sidebar items lists)
            (drover-start)
            (with-selected-frame frame
              (when sidebar
                (drover-list--show-side))
              (when items
                (drover-items--show-side))
              (dolist (window lists)
                (when (window-live-p window)
                  (drover-list--show window))))))))))

(defun drover-desktop--room (frame window side width)
  "Return the pixels WINDOW, a side window of FRAME, takes from the main window.
When WINDOW is nil, those it would take on SIDE, WIDTH columns wide.  One
above or below the main window takes none of its width."
  (cond ((not (memq (if window (window-parameter window 'window-side) side) '(left right))) 0)
        (window (window-pixel-width window))
        (t (* width (frame-char-width frame)))))

;;;###autoload
(defun drover-main-width (&optional frame)
  "Return the pixels the main window of FRAME has beside both side lists.
The lists are the sidebar (see `drover-list-side') and the list of items
\(see `drover-items'), whether they show or not: one that shows counts
as wide as it is, one that does not as wide as it would be.  Other side
windows do not count.  FRAME defaults to the selected frame."
  (let* ((frame (or frame (selected-frame)))
         (aside (frame-parameter frame 'drover-list-sidebar-aside)))
    (max 1 (- (window-pixel-width (frame-root-window frame))
              (drover-desktop--room frame (drover-list--side-window frame)
                                    (or (plist-get aside :side) drover-list-side-window-side)
                                    (or (plist-get aside :width) drover-list-side-window-width))
              (drover-desktop--room frame (drover-items--side-window frame)
                                    (drover-items--side) drover-list-side-window-width)))))

(provide 'drover-desktop)
;;; drover-desktop.el ends here
