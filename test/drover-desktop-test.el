;;; drover-desktop-test.el --- Tests of the lists' windows across restarts  -*- lexical-binding: t; -*-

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

;; The windows of drover's lists through desktop.el's own file, saved and
;; read in the same Emacs, their buffers killed meanwhile as an Emacs
;; that exits loses them; and the room both side lists take.

;;; Code:

(require 'ert)
(require 'desktop)
(require 'drover-test-helpers)
(require 'drover-desktop)

(defun drover-desktop-test--forget ()
  "Leave one window, and no buffer nor frame parameter of drover's lists."
  (when (timerp drover-desktop--timer)
    (cancel-timer drover-desktop--timer))
  (setq drover-desktop--timer nil)
  (let ((ignore-window-parameters t))
    (delete-other-windows))
  ;; ERT puts back the window a test began with, which desktop may have
  ;; made a side window meanwhile.
  (dolist (parameter '(window-side window-slot no-other-window no-delete-other-windows))
    (set-window-parameter nil parameter nil))
  (set-window-dedicated-p nil nil)
  (dolist (name (list drover-list-sidebar-buffer-name drover-list-buffer-name drover-items-buffer-name))
    (when (get-buffer name)
      (kill-buffer name)))
  (set-frame-parameter nil 'drover-list-sidebar-aside nil)
  (set-frame-parameter nil 'drover-list-sidebar-kept nil)
  (switch-to-buffer "*scratch*"))

(defmacro drover-desktop-test-with (&rest body)
  "Run BODY with a session of the fake backend, one window, and a desktop file.
`restart' saves the desktop, forgets the lists and reads it again, as
Emacs starting anew does, and draws what it restored when its argument
is non-nil."
  (declare (indent 0) (debug t))
  `(drover-test-with-backend (list (drover-test-session "a" :status 'working))
     (let* ((directory (file-name-as-directory (make-temp-file "drover-desktop" t)))
            (desktop-dirname directory)
            (desktop-path (list directory))
            (desktop-restore-frames t)
            (desktop-restore-in-current-display t)
            (desktop-restore-forces-onscreen nil)
            (desktop-restore-eager t)
            (desktop-load-locked-desktop t)
            (desktop-globals-to-save nil)
            (desktop-after-read-hook nil)
            (desktop-file-modtime nil)
            (inhibit-message t)
            (drover-list-side-window-side 'left)
            (drover-list-side-window-width 24)
            (drover-list-side-window-slot 0))
       (cl-flet ((restart (draw)
                   (desktop-save directory t)
                   (drover-desktop-test--forget)
                   ;; It reads nothing in a batch Emacs.
                   (let ((noninteractive nil))
                     (desktop-read directory))
                   (when draw
                     (should (timerp drover-desktop--timer))
                     (cancel-timer drover-desktop--timer)
                     (drover-desktop--draw))))
         (unwind-protect
             (progn
               (drover-desktop-test--forget)
               ,@body)
           (drover-desktop-test--forget)
           (delete-directory directory t))))))

(ert-deftest drover-desktop-test-side-lists-come-back ()
  "The sidebar and the list of items come back where they were, drawn once idle."
  (drover-desktop-test-with
    (drover-list-side)
    (drover-items)
    (restart nil)
    (let ((sidebar (drover-list--side-window))
          (items (drover-items--side-window)))
      ;; There before anything is drawn, so that what starts next has its width.
      (should (window-live-p sidebar))
      (should (window-live-p items))
      (should (eq (window-parameter sidebar 'window-side) 'left))
      (should (eq (window-parameter items 'window-side) 'right))
      (should (= (window-total-width sidebar) 24))
      (should (= (window-total-width items) 24))
      (should (zerop (buffer-size (window-buffer sidebar))))
      (should (eq (buffer-local-value 'major-mode (window-buffer sidebar)) 'drover-list-sidebar-mode))
      (should (eq (buffer-local-value 'major-mode (window-buffer items)) 'drover-items-mode))
      (should (timerp drover-desktop--timer))
      (cancel-timer drover-desktop--timer)
      (setq drover-test-calls nil)
      (drover-desktop--draw)
      (should-not drover-desktop--timer)
      ;; The same windows, drawn, with the settings desktop does not keep.
      (should (eq (drover-list--side-window) sidebar))
      (should (eq (drover-items--side-window) items))
      (should (string-match-p "Session a" (with-current-buffer (window-buffer sidebar) (buffer-string))))
      (should-not (zerop (buffer-size (window-buffer items))))
      (dolist (window (list sidebar items))
        (should (eq (window-dedicated-p window) t))
        (should (window-parameter window 'no-other-window))
        (should (window-parameter window 'no-delete-other-windows))
        (should (window-preserved-size window t))))))

(ert-deftest drover-desktop-test-side-lists-keep-whole-columns ()
  "The pixels the frame has beyond its columns stay with the main window.
A batch Emacs has columns of one pixel: they are told wider as the
windows are settled."
  (drover-desktop-test-with
    (drover-list-side)
    (drover-items)
    (cl-letf* ((settle (symbol-function 'drover-desktop--settle))
               ((symbol-function 'drover-desktop--settle)
                (lambda ()
                  (cl-letf (((symbol-function 'frame-char-width) (lambda (&optional _frame) 5)))
                    (funcall settle)))))
      (restart nil))
    (should-not (memq #'drover-desktop--settle desktop-after-read-hook))
    (dolist (window (list (drover-list--side-window) (drover-items--side-window)))
      (should (= (window-pixel-width window) 20))
      (should (window-preserved-size window t)))
    (should (= (window-pixel-width (window-main-window))
               (- (window-pixel-width (frame-root-window)) 40)))))

(ert-deftest drover-desktop-test-hidden-lists-stay-hidden ()
  "A list hidden as the desktop was saved does not come back shown."
  (drover-desktop-test-with
    (drover-list-side)
    (drover-items)
    (drover-items)
    (should-not (drover-items--side-window))
    (restart t)
    (should (drover-list--side-window))
    (should-not (drover-items--side-window))
    ;; Hidden too, neither comes back; the main window is alone.
    (drover-list-side)
    (restart t)
    (should-not (drover-list--side-window))
    (should (length= (window-list nil 'nomini) 1))))

(ert-deftest drover-desktop-test-list-comes-back ()
  "The list comes back in its window, and the sidebar it had step aside once it leaves."
  (drover-desktop-test-with
    (drover-list-side)
    (drover-list)
    (should-not (drover-list--side-window))
    (restart t)
    (should (equal (buffer-name (window-buffer)) drover-list-buffer-name))
    (should (string-match-p "Session a" (buffer-string)))
    (should-not (drover-list--side-window))
    (switch-to-buffer "*scratch*")
    (drover-list--place-sidebars)
    (should (drover-list--side-window))))

(ert-deftest drover-desktop-test-other-buffers ()
  "A buffer of another name is none of drover's lists, and draws nothing."
  (drover-desktop-test-with
    (should-not (drover-desktop-restore nil "*drover sidebar*<2>" nil))
    (should-not drover-desktop--timer)))

(ert-deftest drover-desktop-test-main-width ()
  "The main window's room is the same whichever side lists show."
  (drover-desktop-test-with
    (let ((wanted (- (window-pixel-width (frame-root-window)) (* 2 24 (frame-char-width)))))
      (should (= (drover-main-width) wanted))
      (drover-list-side)
      (should (= (drover-main-width) wanted))
      (drover-items)
      (should (= (drover-main-width) wanted))
      (should (= (window-pixel-width (window-main-window)) wanted))
      ;; The sidebar aside, beside the list.
      (drover-list)
      (should-not (drover-list--side-window))
      (should (= (drover-main-width) wanted))
      (switch-to-buffer "*scratch*")
      (drover-list--place-sidebars)
      ;; A list made wider counts as wide as it is, aside too.
      (let ((sidebar (drover-list--side-window)))
        (window-preserve-size sidebar t nil)
        (window-resize sidebar 4 t)
        (should (= (window-total-width sidebar) 28))
        (should (= (drover-main-width) (- wanted (* 4 (frame-char-width)))))
        (drover-list)
        (should-not (drover-list--side-window))
        (should (= (drover-main-width) (- wanted (* 4 (frame-char-width))))))
      (drover-desktop-test--forget)
      ;; Above or below, a side list takes no width.
      (let ((drover-list-side-window-side 'top))
        (should (= (drover-main-width) (+ wanted (* 24 (frame-char-width)))))))))

(provide 'drover-desktop-test)
;;; drover-desktop-test.el ends here
