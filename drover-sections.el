;;; drover-sections.el --- Views drawn anew in Magit's sections  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Valentin Leon

;; Author: Valentin Leon <valentin@leon.click>
;; Keywords: internal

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

;; What every view drawn in Magit's sections needs before it draws them
;; again.  Apart from drover-ui.el, which the remote layer loads in an
;; Emacs without Magit's sections, as a phone's.

;;; Code:

(require 'eieio)
(require 'magit-section)

(defconst drover--magit-section-memory
  '(magit-section-pre-command-section
    magit-section-highlight-overlays magit-section-selection-overlays
    magit-section-highlighted-sections magit-section-focused-sections
    magit--context-menu-section magit--ellipses-sections magit-section--opened-sections)
  "The variables where Magit keeps sections of a buffer, or overlays on them.
The last two hold the ellipses it painted and the sections Isearch
opened.")

(defun drover-forget-sections ()
  "Have Magit forget the sections of the current buffer, before it is erased.
Their markers are detached: those of sections no longer drawn stay in
the buffer until collected, and each insertion moves every one, so that
a buffer drawn again and again was drawn slower each time.  Magit
forgets the sections it had highlighted or opened, whose positions are
gone."
  (dolist (variable drover--magit-section-memory)
    (when (boundp variable)
      (set variable nil)))
  (when magit-root-section
    (let ((markers nil))
      (magit-map-sections
       (lambda (section)
         (dolist (position (list (oref section start) (oref section content) (oref section end)))
           (when (markerp position)
             (push position markers)))))
      ;; Detaching a marker finds it from the newest of the buffer: the
      ;; newest first, each is found at once.
      (dolist (marker markers)
        (set-marker marker nil)))))

(provide 'drover-sections)
;;; drover-sections.el ends here
