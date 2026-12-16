;;; mod-recenter-after-jump.el --- Recenter after jump -*- lexical-binding: t -*-

;; Author: James Cherti
;; URL: https://github.com/jamescherti/jc-dev
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 1.0.0
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software: you can redistribute it and/or modify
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

;; When `scroll-conservatively' is >= 101, Emacs never recenters point
;; during redisplay; it scrolls the minimum amount instead.  Jump commands
;; (search, hunk navigation, xref, evil jumps, compilation errors) can
;; then leave point at the very top or bottom edge of the window.
;;
;; This module recenters after such jumps by advising the jump commands
;; and running on jump hooks (`evil-jumps-post-jump-hook',
;; `next-error-hook', `xref-after-jump-hook', `xref-after-return-hook').
;; It only recenters when point actually left the visible portion of the
;; window (via `lightemacs-recenter-maybe'), then forces a redisplay with
;; `scroll-margin' honored so point never rests inside the window
;; margins.  In `xref-after-jump-hook', the built-in `recenter' is
;; replaced with the conditional recentering used by this module.
;;
;; Jumps whose purpose is to show the code at point (next/previous
;; error, next/previous diff hunk) recenter so that point lands
;; `mod-recenter-after-jump-line-position' lines from the top of the
;; window.  Jumps to arbitrary positions (evil jump list, goto-line,
;; goto-mark, search, xref) just recenter in the middle.
;;
;; User options:
;; - `mod-recenter-after-jump-enabled': enable/disable the feature.
;; - `mod-recenter-after-jump-line-position': line position used when
;;   recentering after error and diff-hunk jumps.
;;
;; Advised commands: evil-goto-last-change, evil-goto-last-change-reverse,
;; evil-goto-line, evil-goto-mark, evil-ex-search-next,
;; evil-ex-search-previous, diff-hl-next-hunk, diff-hl-previous-hunk,
;; git-gutter:next-hunk, git-gutter:previous-hunk,
;; flymake-goto-next-error and flymake-goto-prev-error.

;;; Code:

;;; Require

(require 'lightemacs)  ;; lightemacs-recenter-maybe

;;; Main code

(defgroup mod-recenter-after-jump nil
  "Recenter the window after the point jumps out of view."
  :group 'mod-recenter-after-jump
  :prefix "mod-recenter-after-jump-")

(defcustom mod-recenter-after-jump-enabled t
  "Non-nil enables recentering the window when the point jumps out of view.
Recentering only occurs when `scroll-conservatively' is >= 101. The recenter
position can be customized using `mod-recenter-after-jump-line-position'."
  :type 'boolean
  :group 'mod-recenter-after-jump)

(defcustom mod-recenter-after-jump-line-position 12
  "Line position used to recenter after error and diff-hunk jumps.
Jumps whose purpose is to show the code at point (next/previous error,
next/previous diff hunk) recenter so that point lands this many lines from the
top of the window.  Jumps to arbitrary positions instead recenter in the middle
of the window, ignoring this option.
Only used when `mod-recenter-after-jump-enabled' is non-nil and
`scroll-conservatively' is >= 101. A numeric value indicates the number of lines
from the top of the window; nil recenters in the middle."
  :type '(choice (integer :tag "Number of lines from the top of the window")
                 (const :tag "Middle of the window" nil))
  :group 'mod-recenter-after-jump)

;; (defun lightemacs-default-settings--recenter-maybe ()
;;   "Recenter conditionally when `scroll-conservatively' is set to 101 or higher.
;; This ensures that conservative scrolling is preserved while maintaining point
;; visibility when navigation commands are executed."
;;   (when (and lightemacs-maybe-recenter-after-jump
;;              (>= scroll-conservatively 101))
;;     (lightemacs-recenter-maybe lightemacs-maybe-recenter-after-jump-value)))

;; (defun lightemacs-default-settings--recenter-if-point-changes (orig-fun &rest args)
;;   "Recenter window if ORIG-FUN called with ARGS moves point."
;;   (let ((orig-point (point)))
;;     (prog1
;;         (apply orig-fun args)
;;       (unless (= orig-point (point))
;;         (recenter)))))

;; TODO lightemacs?
(defvar mod-recenter-after-jump--scroll-margin 7
  "Minimum number of screen lines to keep around point.")

;; TODO lightemacs?
;; (defun lightemacs-default-settings--enforce-scroll-margin ()
;;   "Keep point away from the top and bottom of the window.
;; This does not depend on the value of `scroll-margin'."
;;   (let* ((window (selected-window))
;;          (height (window-body-height window))
;;          (margin (min lightemacs--scroll-margin (/ height 4))))
;;     (when (and (> margin 0)
;;                (not (minibufferp))
;;                (eq (window-buffer window) (current-buffer)))
;;       (let ((point-line (count-screen-lines (window-start window) (point) t window)))
;;         (cond
;;          ((< point-line margin)
;;           (recenter margin))
;;          ((> point-line (- height margin 1))
;;           (recenter (- -1 margin))))))))

;; TODO lightemacs?
(defun mod-recenter-after-jump--force-scroll-margin (&optional window)
  "Force redisplay of WINDOW with `scroll-margin' bound.
WINDOW defaults to the selected window."
  (let ((window (or window (selected-window))))
    (when (and (window-live-p window)
               (eq (window-buffer window) (current-buffer)))
      (let ((scroll-margin mod-recenter-after-jump--scroll-margin))
        (force-window-update window)
        (redisplay t)))))

(defun mod-recenter-after-jump--recenter-maybe (&optional line-position)
  "Recenter after a jump when the selected window displays this buffer.
LINE-POSITION is the number of lines from the top of the window used when
recentering; nil recenters in the middle."
  (let ((window (selected-window)))
    (when (eq (window-buffer window) (current-buffer))
      (when (and mod-recenter-after-jump-enabled
                 (>= scroll-conservatively 101))
        (lightemacs-recenter-maybe line-position)
        (mod-recenter-after-jump--force-scroll-margin window)))))

;; Errors and diff hunks: the code at point must be shown, so recentering
;; places point `mod-recenter-after-jump-line-position' lines from the top.
;; Jumps to arbitrary positions just recenter in the middle.
(defun mod-recenter-after-jump--recenter-at-line-position-maybe ()
  "Recenter using `mod-recenter-after-jump-line-position'."
  (mod-recenter-after-jump--recenter-maybe mod-recenter-after-jump-line-position))

(defun mod-recenter-after-jump--recenter-centered-maybe ()
  "Recenter in the middle of the window."
  (mod-recenter-after-jump--recenter-maybe))

(defun mod-recenter-after-jump--advice-recenter-centered-maybe (fn &rest args)
  "Call FN with ARGS, then recenter in the middle after it returns."
  (prog1
      (apply fn args)
    (mod-recenter-after-jump--recenter-centered-maybe)))

(defun mod-recenter-after-jump--advice-recenter-at-line-position-maybe (fn &rest args)
  "Call FN with ARGS, then recenter at `mod-recenter-after-jump-line-position'."
  (prog1
      (apply fn args)
    (mod-recenter-after-jump--recenter-at-line-position-maybe)))

;; (defun lightemacs-default-settings--recenter-maybe-adjust-arg ()
;;   "Recenter conditionally when `scroll-conservatively' is set to 101 or higher.
;; This ensures that conservative scrolling is preserved while maintaining point
;; visibility when navigation commands are executed."
;;   (when (and lightemacs-maybe-recenter-after-jump
;;              (>= scroll-conservatively 101))
;;     (lightemacs-recenter-maybe lightemacs-maybe-recenter-after-jump-value t)))
;;
;; (defun lightemacs-default-settings--advice-recenter-maybe-adjust-arg (fn &rest args)
;;   "FN is the advised function. ARGS are the function arguments."
;;   (unwind-protect
;;       (apply fn args)
;;     (lightemacs-default-settings--recenter-maybe-adjust-arg)))

;; (defun lightemacs-default-settings--advice-recenter-always (fn &rest args)
;;   "FN is the advised function. ARGS are the function arguments."
;;   (unwind-protect
;;       (apply fn args)
;;     (when (and (eq (current-buffer) (window-buffer))
;;                (not (pos-visible-in-window-p (point))))
;;       (recenter))))

;; (with-eval-after-load 'saveplace  ; TODO test more
;;   (add-hook 'save-place-after-find-file-hook
;;             #'lightemacs-default-settings--recenter-maybe 70))
;;
;; (with-eval-after-load 'imenu  ; TODO test more
;;   (add-hook 'imenu-after-jump-hook
;;             #'lightemacs-default-settings--recenter-maybe 70))
;;
;; (with-eval-after-load 'consult  ; TODO test more
;;   (add-hook 'consult-after-jump-hook
;;             #'lightemacs-default-settings--recenter-maybe 70))
;;
;; (with-eval-after-load 'org-agenda  ; TODO test more
;;   (add-hook 'org-agenda-after-show-hook
;;             #'lightemacs-default-settings--recenter-maybe 70))
;;
;; (with-eval-after-load 'bookmark  ; TODO test more
;;   (add-hook 'bookmark-after-jump-hook
;;             #'lightemacs-default-settings--recenter-maybe 70))

(with-eval-after-load 'evil-commands
  (advice-add 'evil-goto-last-change-reverse :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe)
  (advice-add 'evil-goto-last-change :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe))

(with-eval-after-load 'diff-hl
  (advice-add 'diff-hl-previous-hunk :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe)
  (advice-add 'diff-hl-next-hunk :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe))

(with-eval-after-load 'git-gutter
  (advice-add 'git-gutter:previous-hunk :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe)
  (advice-add 'git-gutter:next-hunk :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe))

(with-eval-after-load 'flymake
  (advice-add 'flymake-goto-next-error :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe)
  (advice-add 'flymake-goto-prev-error :around
              #'mod-recenter-after-jump--advice-recenter-at-line-position-maybe))

(with-eval-after-load 'evil
  ;; NOTE: changed from
  ;; lightemacs-default-settings--advice-recenter-maybe-adjust-arg
  (advice-add 'evil-goto-line :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe)
  ;; NOTE: changed from
  ;; lightemacs-default-settings--advice-recenter-maybe-adjust-arg
  (advice-add 'evil-goto-mark :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe)

  ;; NOTE: changed from
  ;; lightemacs-default-settings--advice-recenter-maybe-adjust-arg
  (advice-add 'evil-ex-search-previous :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe)
  ;; NOTE: changed from
  ;; lightemacs-default-settings--advice-recenter-maybe-adjust-arg
  (advice-add 'evil-ex-search-next :around
              #'mod-recenter-after-jump--advice-recenter-centered-maybe))

;; When the user presses C-o
(unless noninteractive
  ;; NOTE: changed it from
  ;; lightemacs-default-settings--recenter-maybe-adjust-arg
  (add-hook 'evil-jumps-post-jump-hook
            #'mod-recenter-after-jump--recenter-centered-maybe 70))

(with-eval-after-load 'simple
  ;; NOTE: changed it from
  ;; lightemacs-default-settings--recenter-maybe-adjust-arg
  (add-hook 'next-error-hook
            #'mod-recenter-after-jump--recenter-at-line-position-maybe))

(with-eval-after-load 'xref
  (when (boundp 'xref-after-jump-hook)
    (remove-hook 'xref-after-jump-hook 'recenter)

    ;; NOTE: changed it from lightemacs-default-settings--recenter-maybe
    (add-hook 'xref-after-return-hook
              #'mod-recenter-after-jump--recenter-centered-maybe 70)

    ;; NOTE: changed it from lightemacs-default-settings--recenter-maybe
    (add-hook 'xref-after-jump-hook
              #'mod-recenter-after-jump--recenter-centered-maybe 70)))

;;; Provide

(provide 'mod-recenter-after-jump)

;;; mod-recenter-after-jump.el ends here
