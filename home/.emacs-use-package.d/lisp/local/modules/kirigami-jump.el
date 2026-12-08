;;; kirigami-jump.el -- Use Kirigami when jumping to a folded text -*- lexical-binding: t -*-

;; Author: James Cherti
;; URL: https://github.com/jamescherti/jc-dev
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.9.9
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

;; The kirigami-jump package provides an additional layer of integration so that
;; any jump in Emacs automatically makes folded text visible. The benefit is
;; that navigation never lands inside an invisible or partially hidden region.
;;
;; Key advantages:
;;
;; * Jump targets from xref, imenu, consult, bookmarks, save-place, flymake,
;;   org-agenda, evil jumps, and grep are always shown in a fully unfolded
;;   context.
;;
;; * Parent headings are revealed so that the hierarchical position of the jump
;;   target is visible immediately.
;;
;; * Delayed unfolding avoids performance regressions during minibuffer-driven
;;   searches such as consult-ripgrep.
;;
;; * The logic is centralized in one place, rather than having each subsystem
;;   implement its own unfolding behavior.
;;
;; * The behavior is symmetrical across all supported modes because the
;;   unfolding is delegated to Kirigami's unified fold functions.

;;; Code:

;;; Require

;;; Wizard search and replace

(defun my-open-fold-at-point ()
  "Open the fold at point.
When the `kirigami' package is configured, delegate to `kirigami-open-fold'."
  (when (and (require 'kirigami nil t)
             (fboundp 'kirigami-open-fold))
    (ignore-errors
      (kirigami-open-fold))))

(add-hook 'replace-update-post-hook #'my-open-fold-at-point)

;;; Kirigami

(require 'kirigami)
;; FIX shut up
;; (require 'le-shut-up)

(defvar kirigami-jump-ignore-commands '(evil-goto-first-line))

(defvar-local kirigami-jump--last-opened-point nil
  "Buffer-local record coco of the point where the last fold was opened.")

(defun kirigami-jump--reset-last-point ()
  "Reset the last opened point state upon cursor movement.
This function runs on `post-command-hook'. When the cursor moves away from
`kirigami-jump--last-opened-point', it resets the variable to nil and removes
itself from the hook to conserve resources."
  (when kirigami-jump--last-opened-point
    (setq kirigami-jump--last-opened-point nil)
    (remove-hook 'post-command-hook #'kirigami-jump--reset-last-point t)))

(defun kirigami-jump--open-fold (&rest _args)
  "Ensure the current heading and body are fully visible.
This command will only open the fold if `kirigami-jump--last-opened-point'
is nil or differs from the current point."
  (interactive)
  ;; TODO why is this called on minibuffer when i search and or replace with
  ;; evil?
  (unless (minibufferp)
    ;; (message "[KIRIGAMI] JUMP OPEN FOLD")
    (let ((command this-command)
          (inhibit-message t))
      (unless (region-active-p)
        ;; Check if the current point differs from the stored point
        (when (and (not (memq command kirigami-jump-ignore-commands))
                   (or (not kirigami-jump--last-opened-point)
                       (not (eq (point) kirigami-jump--last-opened-point))))
          ;; Update the buffer-local variable before opening the fold
          (setq kirigami-jump--last-opened-point (point))

          ;; Add to post-command-hook to ensure the "gate" resets when the user
          ;; moves manually
          (add-hook 'post-command-hook #'kirigami-jump--reset-last-point -40 t)

          (ignore-errors
            (kirigami-open-fold)))))))

(defun kirigami-jump--around-outline-show-entry (fn &rest args)
  "FN is the advised function. ARGS are the function arguments."
  (let ((command this-command))
    (unwind-protect
        (apply fn args)
      (when (not (memq command kirigami-jump-ignore-commands))
        (kirigami-jump--open-fold)))))

(defun kirigami-jump--outline-after-jump-when-not-minibuffer ()
  "Use `run-at-time' or `run-with-idle-timer' to defer expensive work."
  ;; Checking minibufferp fixes consult fd and ripgrep slow down
  (unless (minibufferp)
    ;; (run-with-idle-timer 0 nil #'kirigami-jump--outline-open-parent-headers)
    (run-with-idle-timer 0 nil #'kirigami-jump--open-fold)))

(defun kirigami-jump--delayed-open-parent-headers ()
  "Use `run-at-time' or `run-with-idle-timer' to defer expensive work."
  ;; (run-with-idle-timer 0 nil #'kirigami-jump--outline-open-parent-headers)
  (run-with-idle-timer 0 nil #'kirigami-jump--open-fold))

(defun kirigami-jump--ediff-prepare-buffer ()
  "Function to run when the Ediff Control Panel is started."
  ;; (current-buffer) is the Ediff Control Panel
  (message "Ediff session started.")
  (let ((inhibit-message t))
    (ignore-errors
      (kirigami-open-folds))))

(defun kirigami-jump--set-hooks (enable)
  "Enable or disable hooks and advices for automatic unfolding.
If ENABLE is non-nil, install hooks. Otherwise remove them."
  (let ((fn (if enable #'add-hook #'remove-hook)))
    (with-eval-after-load 'xref
      (funcall fn 'xref-after-jump-hook #'kirigami-jump--open-fold -80))

    (funcall fn 'ediff-prepare-buffer-hook #'kirigami-jump--ediff-prepare-buffer)

    ;; TODO add this to kirigami
    ;; TODO it opens so many things. this is not usable
    ;; (if enable
    ;;     (setq outline-isearch-open-invisible-function 'kirigami-jump--open-fold)
    ;;   (setq outline-isearch-open-invisible-function 'outline-isearch-open-invisible))

    ;; When pressing C-o for instance
    (with-eval-after-load 'evil
      (funcall fn 'evil-jumps-post-jump-hook #'kirigami-jump--open-fold -80))

    (with-eval-after-load 'saveplace
      (funcall fn 'save-place-after-find-file-hook #'kirigami-jump--open-fold -80))

    (with-eval-after-load 'bookmark
      (funcall fn 'bookmark-after-jump-hook #'kirigami-jump--open-fold -80))

    ;; grep-mode --> file
    (with-eval-after-load 'simple
      (funcall fn 'next-error-hook #'kirigami-jump--open-fold -80))

    ;; -----------------------------
    ;; OPEN PARENT HEADERS
    ;; Generally useful when parts of it are open
    ;; -----------------------------

    ;; For instance: `consult-line'
    ;; Seems to use my-outline-isearch-open-invisible-function
    (with-eval-after-load 'imenu
      (funcall fn 'imenu-after-jump-hook #'kirigami-jump--delayed-open-parent-headers -80))

    (add-hook 'local-modules-redirect-after-jump-hook 'kirigami-jump--outline-after-jump-when-not-minibuffer)

    (with-eval-after-load 'consult
      (setq consult-after-jump-hook nil)
      ;; NOTE: I removed recenter from consult-after-jump-hook because it
      ;; recenters even when it is not necessary.
      (add-hook 'consult-after-jump-hook 'recenter)
      (funcall fn 'consult-after-jump-hook #'kirigami-jump--outline-after-jump-when-not-minibuffer -80))
    ;; (add-hook 'consult-after-jump-hook #'(lambda() (message "AFTER JUMP")))

    ;; org agendo to TODO entry
    (with-eval-after-load 'org-agenda
      (funcall fn 'org-agenda-after-show-hook #'kirigami-jump--delayed-open-parent-headers -80)))
  (if enable
      (progn
        ;; ENABLE
        (with-eval-after-load 'flymake
          (advice-add 'flymake-goto-next-error :around #'kirigami-jump--around-outline-show-entry)
          (advice-add 'flymake-goto-prev-error :around #'kirigami-jump--around-outline-show-entry))

        ;; Unfold after going to a mark
        (with-eval-after-load 'evil
          ;; When using :number to jump to a line
          ;; TODO bug when pressing gg

          ;; Search with n
          ;; NOTE causes problems. cursor moves on its own somes, not where
          ;; the searched text is
          ;; TODO too slow. implement restoring window start when it opens for real
          ;; (advice-add 'evil-ex-search :around #'kirigami-jump--around-outline-show-entry)

          ;; Search with
          ;; NOTE causes problems. cursor moves on its own somes, not where
          ;; the searched text is
          ;; TODO too slow. implement restoring window start when it opens for real
          ;; (advice-add 'evil-ex-search-forward :around #'kirigami-jump--around-outline-show-entry)

          (with-eval-after-load 'evil-commands
            (advice-add 'evil-goto-line :around #'kirigami-jump--around-outline-show-entry)
            (advice-add 'evil-goto-mark :around #'kirigami-jump--around-outline-show-entry))))
    ;; DISABLE
    (with-eval-after-load 'flymake
      (advice-remove 'flymake-goto-next-error #'kirigami-jump--around-outline-show-entry)
      (advice-remove 'flymake-goto-prev-error #'kirigami-jump--around-outline-show-entry))

    (with-eval-after-load 'evil
      (advice-remove 'evil-goto-line #'kirigami-jump--around-outline-show-entry)
      (advice-remove 'evil-goto-mark #'kirigami-jump--around-outline-show-entry))))

(define-minor-mode kirigami-jump-mode
  "Enhancements for `jump-mode', `jump-minor-mode', and related modes.
Optional enhancements for `jump-mode', `jump-minor-mode', and related
modes such as `jump-indent-mode' and `org-mode'."
  :global t
  :lighter " KirigamiJ"
  :group 'kirigami-jump
  (if kirigami-jump-mode
      (kirigami-jump--set-hooks t)
    (kirigami-jump--set-hooks nil)))

(provide 'kirigami-jump)

;; Local variables:
;; env-allow-syntax-checker-package-lint: nil
;; byte-compile-warnings: (not free-vars)
;; End:

;;; kirigami-jump.el ends here
