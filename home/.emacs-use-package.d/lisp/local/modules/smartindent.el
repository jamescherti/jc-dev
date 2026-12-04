;;; smartindent.el --- Enhance code indentation -*- lexical-binding: t -*-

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

;;; Code:

(require 'my-defun)

;;; Indent style

;; Bind the RET key to `comment-indent-new-line'. This ensures that pressing
;; Enter within a comment context will both insert a new line and correctly
;; indent it to match the comment's indentation level, facilitating more
;; consistent formatting of multi-line comments.
;; TODO lightemacs?
(unless noninteractive
  ;; RET: Rebound to 'comment-indent-new-line'. This ensures that pressing Enter
  ;; inside or after a comment block correctly continues the comment structure
  ;; with proper indentation, a standard practice for maintaining clean source
  ;; code documentation.
  (global-set-key (kbd "RET") #'comment-indent-new-line)

  ;; C-<return>: Explicitly mapped to 'newline-and-indent'. This gives the user
  ;; a dedicated shortcut to create a new line with proper indentation on
  ;; demand, rather than relying on automatic triggers.
  (global-set-key (kbd "C-<return>") #'newline-and-indent))

(defun lightemacs--setup-indent-relative ()
  "Indent-line relative."
  (setq-local indent-line-function #'lightemacs-indent-relative))

(defun lightemacs-indent-relative ()
  "Indent based on the previous non-blank line with lookahead for blocks.

This function wraps `indent-relative' with the following enhancements:

1. Strict First-Column Alignment: It hardcodes the `:first-only' flag, meaning
   it will only ever align to the first text column of the previous line,
   ignoring subsequent words (unlike the default `indent-relative' behavior).

2. Strict Tab Fallback: It suppresses the `tab-to-tab-stop' fallback unless
   the command was triggered by an explicit Tab key press. This prevents
   unwanted tab stops when pressing Return.

3. Lookahead Alignment: If inserting a blank line above an indented block
   (e.g., in YAML), it checks the indentation of the next line. If the next
   line is indented deeper than the current line, it aligns the current line
   to match the next line."

  (let ((orig-point (point)))
    (indent-relative :first-only :unindented-ok)

    ;; Proximity matters
    ;;
    ;; When there is a non empty line after this line, indent exactly the same
    ;; as the next line.
    ;;
    ;; This is useful for Yaml, Bash, Python... For example:
    ;;
    ;; Yaml
    ;; ----
    ;; - name: Create file /etc/profile.d/mozilla-custom-wayland.sh
    ;;   ansible.builtin.copy: |     <-------------- Press enter here
    ;;     |     <------- Same indentation as next line
    ;;     dest: /etc/profile.d/mozilla-custom-wayland.sh
    ;;
    ;; Python
    ;; ------
    ;; while True:
    ;;   if True: |     <-------------- Press enter here
    ;;     |     <------- Same indentation as next line
    ;;     print("Hello world")
    ;;
    ;; Exception
    ;; ---------
    ;; def __init__(self, base_url: str, username: str, app_password: str):
    ;;     """Initialize the WordPress API client.
    ;;     Args:
    ;;         base_url: The base URL of the WordPress site
    ;;             (e.g., 'https://example.com'). | <---- Press enter here
    ;;             |   <---- the cursor should land here
    ;;         username: The WordPress admin username.
    ;;         app_password: The application password generated in WordPress.
    ;; TODO how to reliably check if a line is empty (ignore comments)
    ;;      something builtin.
    (let* ((prev-indentation (save-excursion
                               ;; 0 = Successfully moved forward
                               (when (= 0 (forward-line -1))
                                 (let ((contains-text (not (looking-at-p "^[ \t]*$"))))
                                   (when contains-text
                                     (current-indentation))))))
           (next-indentation (save-excursion
                               ;; 0 = Successfully moved forward
                               (when (= 0 (forward-line 1))
                                 (let ((contains-text (not (looking-at-p "^[ \t]*$"))))
                                   (when contains-text
                                     (current-indentation))))))
           ;; Current indentation is the same as the previous non empty line
           (cur-indentation (when next-indentation
                              (current-indentation))))
      (when (and next-indentation
                 cur-indentation
                 prev-indentation
                 ;; Exception: when the previous line is non empty
                 (< prev-indentation next-indentation)
                 (/= next-indentation cur-indentation))
        (indent-line-to next-indentation)))

    ;; Indent when the user presses tab
    (when (and (= orig-point (point))
               (memq last-command-event '(?\t tab)))
      (tab-to-tab-stop))))

;; (add-hook 'bash-ts-mode-hook #'lightemacs--setup-indent-relative)
;; (add-hook 'sh-mode-hook #'lightemacs--setup-indent-relative)

;; (add-hook 'python-mode-hook #'lightemacs--setup-indent-relative)
;; (add-hook 'python-ts-mode-hook #'lightemacs--setup-indent-relative)

;; TODO lightemacs yaml?
(add-hook 'yaml-mode-hook #'lightemacs--setup-indent-relative)
(add-hook 'yaml-ts-mode-hook #'lightemacs--setup-indent-relative)

(add-hook 'haskell-ts-mode-hook #'lightemacs--setup-indent-relative)

(add-hook 'txt-file-mode-hook #'lightemacs--setup-indent-relative)

;;; smartindent-indent-relative-to-visible

(defun smartindent-indent-relative-to-visible ()
  "Indent to the next indent point in the previous visible, non-empty line.

An indent point is a non-whitespace character following whitespace.

If FIRST-ONLY is non-nil, indent to the first such point.

If no suitable indent point is found and UNINDENTED-OK is nil, fall back to
`tab-to-tab-stop`."
  (interactive "P")
  (let ((first-only t)
        (unindented-ok t))
    (when (and abbrev-mode
               (eq (char-syntax (preceding-char)) ?w))
      (expand-abbrev))
    (let ((start-column (current-column))
          indent)
      (save-excursion
        (my-beginning-of-line)
        (while (and (not (bobp))
                    (progn
                      (forward-line -1)
                      (or (invisible-p (point))
                          (save-excursion
                            (my-beginning-of-line)
                            (looking-at-p "^[ \t]*$"))))))
        (cond
         ((and (derived-mode-p 'yaml-mode
                               'yaml-ts-mode)
               (looking-at "^[ \t]*-"))
          (save-excursion
            (my-beginning-of-line)
            (search-forward "-" nil t)
            (setq indent (+ 1 (current-column)))))
         (t
          (let ((end (save-excursion
                       (forward-line 1)
                       (point))))
            (move-to-column start-column)
            (when (> (current-column) start-column)
              (backward-char 1))
            (if (> (current-column) start-column)
                (backward-char 1))
            (or (looking-at "[ \t]")
                first-only
                (skip-chars-forward "^ \t" end))
            (skip-chars-forward " \t" end)
            (or (= (point) end)
                (setq indent (current-column)))))))
      (cond
       (indent
        (let ((opoint (point-marker)))
          (indent-to indent 0)
          (if (> opoint (point))
              (goto-char opoint))
          (move-marker opoint nil)))
       (unindented-ok nil)
       (t
        (tab-to-tab-stop))))))

;;; DISABLE

;; Disable 'electric-indent-mode' globally. This mode is the root cause of
;; unexpected cursor jumps and re-indentation triggered by character insertion.
;; By setting it to -1 and ensuring the default value is nil, we guarantee that
;; typing or pressing Enter never triggers automatic reformatting, providing a
;; consistent experience across all buffers.
;; (with-eval-after-load 'electric
;;   (when (bound-and-true-p electric-indent-mode)
;;     (electric-indent-mode -1))
;;   (setq-default electric-indent-mode nil)
;;   (advice-add 'electric-indent-mode :override #'ignore)
;;   (advice-add 'electric-indent-local-mode :override #'ignore))

;; In certain modes (like `text-mode'), pressing Return multiple times causes
;; Emacs to lose your current indentation. The cursor drops to column 0 on
;; consecutive blank lines instead of maintaining the indent level.
;;
;; The Cause:
;;
;; When you create a new indented line, Emacs runs `indent-according-to-mode'.
;; If the mode's specific indentation function (such as `indent-relative') is
;; listed in `indent-line-ignored-functions', Emacs intercepts the call. Instead
;; of running the proper function, Emacs applies a basic fallback that only
;; checks the immediately preceding line. If that preceding line is blank, the
;; fallback fails and sets the indentation to zero.
;;
;; The Solution:
;;
;; By setting `indent-line-ignored-functions' to nil globally, we disable this
;; interception mechanism completely. This forces Emacs to always execute the
;; assigned `indent-line-function'. These underlying functions already have the
;; proper logic to scan backward over multiple blank lines until they find actual
;; text to copy the indentation from. Clearing the ignore list ensures these
;; functions are permitted to run and do their job.
;;
;; TODO send an issue to Emacs?
;; (setq-default indent-line-ignored-functions nil)
;; (with-eval-after-load 'indent
;;   (push 'lightemacs-indent-relative indent-line-ignored-functions))

;;; Provide

(provide 'smartindent)

;; Local variables:
;; byte-compile-warnings: (not free-vars)
;; env-allow-syntax-checker-package-lint: nil
;; End:

;;; smartindent.el ends here
