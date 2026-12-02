;;; mod-misc.el --- mod-misc -*- lexical-binding: t -*-

;; Author: James Cherti
;; URL: https://github.com/jamescherti/jc-dev
;; Package-Requires: ((emacs "29.1"))
;; Keywords: maint
;; Version: 0.0.9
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

;; Miscellaneous.

;;; Code:

;;; Require

(require 'my-defun)
(require 'cl-lib)
(require 'seq)

;;; Speed

;; The dired-filter--update function is firing while you interact with the
;; minibuffer, causing revert-buffer to run repeatedly. You can advise this
;; function to abort if the minibuffer is active.

(defun my-inhibit-dired-filter-in-minibuffer-a (orig-fun &rest args)
  "Advise ORIG-FUN to inhibit execution while the minibuffer is active.
ARGS are the arguments passed to the original function."
  (unless (active-minibuffer-window)
    (apply orig-fun args)))

(with-eval-after-load 'dired-filter
  ;; TODO lightemacs?
  (advice-add 'dired-filter--update :around #'my-inhibit-dired-filter-in-minibuffer-a))

;;; Patches

;; (with-eval-after-load 'php-ts-mode
;;   (when (fboundp 'treesit-node-at)
;;     (defun php-ts-mode--parent-html-heuristic (node parent bol &rest _)
;;       "Return position based on html indentation.
;;
;; NODE is the tree-sitter node being indented.
;; PARENT is the parent of NODE.
;; BOL is the beginning of non-whitespace characters of the current line.
;; _ captures any remaining arguments passed by the indentation engine.
;;
;; Return 0 if the NODE is after the </html>.  If
;; `php-ts-mode-html-relative-indent' is not nil return the indentation
;; point of the last word before the NODE, plus the indentation offset,
;; otherwise return only the indentation point.  If there is no HTML tag,
;; it returns 0 as a fallback.  When NODE is nil it behaves
;; like \"prev-siblings\" of `treesit-simple-indent-presets'.  It can be
;; used when you want to indent PHP code relative to the HTML."
;;       (save-excursion
;;         (cond
;;          ((eq php-ts-mode-html-relative-indent 'ignore) (line-beginning-position))
;;          ((let ((node-start (treesit-node-start parent)))
;;             (and node-start
;;                  ;; Prevent "Invalid search bound (wrong side of point)"
;;                  ;; errors when `point' is positioned before the start of
;;                  ;; the tree-sitter parent node (e.g., during indentation
;;                  ;; with `indent-for-tab-command' after `open-line').
;;                  (>= (point) node-start)
;;                  (search-backward "</html>" node-start t 1)))
;;           (line-beginning-position))
;;          ((null node) (apply (alist-get 'prev-sibling treesit-simple-indent-presets) node parent bol nil))
;;          (t (if-let* ((html-node (treesit-search-forward
;;                                   node
;;                                   (lambda (n)
;;                                     (and (equal (treesit-node-type n) "text")
;;                                          (treesit-node-eq (treesit-node-parent n) parent)))
;;                                   t))
;;                       (end-html (treesit-node-end html-node)))
;;                 (progn
;;                   (goto-char end-html)
;;                   ;; go to the start of the last tag
;;                   ;; of the "text" node
;;                   (backward-word)
;;                   (back-to-indentation)
;;                   (cond
;;                    ;; shebang or comment before <?php
;;                    ((string-equal (treesit-node-type (treesit-node-at (point) 'html)) "text") (point))
;;                    (php-ts-mode-html-relative-indent (+ (point) php-ts-html-indent-offset))
;;                    (t (point))))
;;               0)))))))

;;; tab bar history

;; Replaces `winner-mode'
;; (add-hook 'lightemacs-after-init-hook #'tab-bar-history-mode)

;;; guess tab width

(defvar lightemacs-sync-tab-width t
  "Whether to synchronize `tab-width' with the major mode indent offset.
When non-nil, `tab-width' is updated automatically when a major mode loads.")

(defun lightemacs--guess-indent-offset ()
  "Guess and return the indentation offset of the current major mode."
  ;; `org-mode' tab-width should remain 8
  (cond
   ((derived-mode-p 'yaml-ts-mode)
    ;; The `yaml-ts-mode' mode doesn't have an offset variable
    2)

   ((derived-mode-p 'org-mode)
    ;; Org mode relies on a fixed tab width of 8 due to how it handles
    ;; document structure and layout elements.
    nil)

   (t
    (let* ((mode-str (symbol-name major-mode))
           (base-name (cond ((string-suffix-p "-ts-mode" mode-str)
                             (substring mode-str 0 -8))
                            ((string-suffix-p "-mode" mode-str)
                             (substring mode-str 0 -5))
                            (t mode-str)))
           (suffixes '("-indent-offset"
                       "-offset"
                       "-basic-offset"
                       "-indent-level"
                       "-tab-width")))
      (catch 'found
        ;; Iterate through standard suffix conventions
        (dolist (suffix suffixes)
          (let ((var (intern-soft (concat base-name suffix))))
            (when (and var
                       (boundp var)
                       (numberp (symbol-value var)))
              (throw 'found (symbol-value var)))))

        ;; Fallback to C-style basic offset
        (when (and (boundp 'c-basic-offset) (numberp c-basic-offset))
          (throw 'found c-basic-offset))

        ;; Fallback to standard Emacs indent variable
        (when (and (boundp 'standard-indent) (numberp standard-indent))
          (throw 'found standard-indent))

        nil)))))

(defun lightemacs--set-tab-width ()
  "Synchronize `tab-width' with the mode offset."
  (when-let* ((val (lightemacs--guess-indent-offset)))
    (when val
      (setq-local tab-width val))))

(when lightemacs-sync-tab-width
  (add-hook 'after-change-major-mode-hook #'lightemacs--set-tab-width -10))

;;; Fix indirect buffers bug

;; URL: https://lists.gnu.org/archive/html/bug-gnu-emacs/2026-08/msg00904.html
;; Article: https://www.jamescherti.com/restore-emacs-tree-sitter-syntax-highlighting-in-indirect-buffers/

;; Author: James Cherti
;; License: GPL
;; URL: https://lists.gnu.org/archive/html/bug-gnu-emacs/2026-08/msg00904.html

(defun initialize-indirect-buffer-treesit-parsers ()
  "Initialize tree-sitter parsers in indirect buffers based on the base buffer."
  (when (and (fboundp 'treesit-major-mode-setup)
             (fboundp 'treesit-parser-create))
    (let* ((base (buffer-base-buffer))
           ;; If this is an indirect buffer, switch context to the base buffer
           ;; to retrieve its active parsers.
           (parser-list (and base
                             (with-current-buffer base
                               (my-tree-sitter-p)))))
      (when parser-list
        ;; Instantiate identical parsers for this indirect buffer.
        (dolist (parser parser-list)
          (treesit-parser-create (treesit-parser-language parser)))

        ;; Activate tree-sitter features (such as font-lock and indentation).
        (treesit-major-mode-setup)

        ;; Force an immediate font-lock refresh
        (when (fboundp 'font-lock-flush)
          (font-lock-flush))))))

(when (>= emacs-major-version 31)
  (add-hook 'clone-indirect-buffer-hook #'initialize-indirect-buffer-treesit-parsers))

;;; Packages TODO lightemacs?

;; (use-package cond-let
;;   :defer t)

;; (use-package transient
;;   :defer t)

;;; Modeline

;; (setq mode-line-percent-position nil)

;; (add-hook 'lightemacs-after-init-hook #'display-time-mode)

(defun mode-line-right ()
  "Render the `mode-line-right-format'."
  (let* ((mode-line-right-format '(mode-line-front-space
                                   mode-line-misc-info
                                   mode-line-end-spaces))
         (formatted-line (format-mode-line mode-line-right-format)))
    (list (propertize
           " "
           'display
           `(space :align-to (+ 2
                                (- right
                                   (+ ,(string-width formatted-line) right-fringe
                                      right-margin)))))
          formatted-line)))

(defun my-gc-cons-threshold-mode-line ()
  "Return a short string with the current `gc-cons-threshold`."
  (format " GC:%s" (cond
                    ((= gc-cons-threshold most-positive-fixnum) "∞")
                    (t (format "%sM" (/ gc-cons-threshold 1000000))))))

(setq-default mode-line-position '("%l:%c  |  %p"))

(unless noninteractive
  (setq display-time-mail-function #'ignore
        display-time-mail-string ""
        display-time-mail-directory nil
        display-time-use-mail-icon nil
        display-time-mail-face nil
        display-time-format " %Y-%m-%d  %I:%M %p")

  (setq-default mode-line-format
                '("%e"
                  mode-line-front-space
                  mode-line-modified
                  "  |  "
                  ;; mode-line-buffer-identification
                  (:eval
                   (if (and buffer-file-name
                            (eq (frame-parameter nil 'fullscreen) 'maximized))
                       (propertize (abbreviate-file-name buffer-file-name)
                                   'face 'mode-line-buffer-id
                                   'help-echo buffer-file-name)
                     mode-line-buffer-identification))
                  "  |  "
                  (vc-mode vc-mode)
                  (:eval
                   (if (fboundp 'my-project-name)
                       (let ((project-name (my-project-name)))
                         (if project-name
                             (format "  |  Project:%s" project-name)
                           (format "  |  Dir:%s"
                                   (abbreviate-file-name
                                    (condition-case nil
                                        (buffer-cwd)
                                      (error
                                       default-directory))))))
                     "")
                   )
                  "  |  "
                  mode-line-position
                  ;; Inclusion of major and minor modes
                  ;; "  |  "
                  ;; mode-line-modes
                  (:eval
                   (let ((ref (bound-and-true-p diff-hl-reference-revision)))
                     (when (and (bound-and-true-p diff-hl-mode) ref)
                       (format "  |  diff-hl-ref:%s" ref))))
                  "  |  "
                  (:eval (my-gc-cons-threshold-mode-line))
                  ;; mode-line-modes
                  ;; Slow eval
                  (:eval (mode-line-right)))))

;;; Fringe

;; TODO minimal-emacs?

(defun my-setup-fringe (&optional frame)
  "Set the fringe width based on the current FRAME."
  (with-selected-frame (or frame (selected-frame))
    (fringe-mode (frame-char-width))))

(if (daemonp)
    (add-hook 'after-make-frame-functions #'my-setup-fringe)
  (my-setup-fringe))

;;; Scroll

(setq
 ;; TODO lightemacs. It fixes bugs in tree sitter, maybe
 ;; redisplay-skip-fontification-on-input nil

 ;; Here is exactly how (setq scroll-conservatively 9) works:
 ;;
 ;; Small jumps (<= 9 lines off-screen): Emacs scrolls the window just
 ;; enough to bring the cursor back into view.
 ;;
 ;; Large jumps (> 9 lines off-screen): Emacs gives up on scrolling and
 ;; recenters the window.
 scroll-conservatively 20
 ;; scroll-conservatively most-positive-fixnum

 ;; Setting scroll-conservatively to most-positive-fixnum: By default, when
 ;; your cursor moves off the screen, Emacs recenters the window so the
 ;; cursor is in the middle. This causes a sudden visual jump that makes it
 ;; easy to lose your place in the file. Setting scroll-conservatively to a
 ;; value greater than 100 (like 10000) disables this recentering
 ;; completely. Instead, Emacs will only scroll the window by the exact
 ;; number of lines needed to bring the cursor back into view.
 ;;
 ;; Setting scroll-step to 1: This variable tells Emacs to scroll by
 ;; exactly one line at a time when the cursor moves off-screen.
 ;; scroll-conservatively most-positive-fixnum

 ;; In modern Emacs, if using scroll-conservatively, scroll-step is
 ;; completely redundant. Setting scroll-step 1 is a legacy holdover from
 ;; older versions of Emacs before scroll-conservatively was fully
 ;; implemented. You can safely delete scroll-step 1 from your
 ;; configuration entirely.
 ;; scroll-step 10

 next-screen-context-lines 0
 fast-but-imprecise-scrolling nil
 )

;; Disable the optimization locally for dired to guarantee directory
;; fontification
;; (add-hook 'dired-mode-hook
;;           (lambda ()
;;             (setq-local redisplay-skip-fontification-on-input nil)))

;; The number of lines to try scrolling a window by when point moves out.
;; If that fails to bring point back on frame, point is centered instead.
;; If this is zero, point is always centered after it moves off frame.
;; If you want scrolling to always be a line at a time, you should set
;; 'scroll-conservatively' to a large value rather than set this to 1.

;; scroll-conservatively replaces scroll-step
;; (setq scroll-step 1)

;; Scroll Aggressively
;; - scroll-up-aggressively: Controls how far Emacs lets the point get from the
;;   bottom of the window before it scrolls.
;; - scroll-down-aggressively: Controls how far the point can get from the top
;;   of the window before scrolling.
;;
;; 0.01 means 'scroll as soon as the point starts moving away from the edge.'.
;; 1 would mean 'wait until the point is almost off the screen.'
;;
;; What happens with 0.01: When you scroll down (e.g., pressing C-n or C-v),
;; Emacs will try to keep the point near the top of the screen. When you scroll
;; up, Emacs will keep the point near the bottom.
;;
;; In Emacs, when you move the cursor (called the point) up or down, sometimes
;; the screen scrolls to keep the point visible. The variables
;; scroll-up-aggressively and scroll-down-aggressively control how soon that
;; scrolling happens.
;;
;; Benefits:
;; - Provides a more "stick-to-edge" scrolling experience, which many users find
;;   helpful when reading or editing code sequentially from top to bottom (e.g.,
;;   in programming).
;; - Avoids excessive recentring, giving a more predictable and less jumpy scroll.
;;
;; Also emacs by default will jump around a lot when scrolling a buffer with
;; images. Set the following variables to prevent that:
;; (setq scroll-up-aggressively 0.0
;;       scroll-down-aggressively 0.0)

(setq

 ;; Setting this to nil prevents Emacs from snapping the viewport to fit the
 ;; entire line when point moves to a partially visible line.
 ;;
 ;; Background: By default (t), if point lands on a line at the window edge
 ;; that is only partially visible, Emacs shifts the viewport to force the
 ;; entire line into view. This disrupts smooth scrolling and causes abrupt
 ;; visual shifts, especially when traversing large inline images or long
 ;; wrapped blocks of text.
 ;;
 ;; Trade-offs: Disabling this feature (nil) ensures predictable, continuous
 ;; scrolling. The only side effect is that point may reside on a line that
 ;; is cut off at the top or bottom edge of the window.
 ;;
 ;; Note: Recently disabled to investigate potential secondary issues.
 ;; TODO minimal emacs?
 ;; make-cursor-line-fully-visible nil
 )

;; Keep at least 1 line of context above and below the cursor
;; This forces Emacs to start scrolling before the cursor reaches the absolute
;; edge of the window. This ensures the cursor always rests on a line that is
;; 100% visible because there is always a buffer line below it.
;; (setq scroll-margin 1)

;; scroll-margin: Setting this to 0 ensures that the cursor can sit on the
;; absolute top or bottom line of the window. If this is set to a positive
;; integer (like 3 or 5), Emacs will force the screen to scroll before you reach
;; the edge.
;; (setq scroll-margin 0)

;;; Security issue

;; https://eshelyaron.com/posts/2026-08-06-emacs-arbitrary-code-execution-returns.html

;; A workaround patch (Commit 8466eb44) was applied to the emacs-31 release
;; branch on August 5, 2026. Early pretest versions of Emacs 31 do not
;; include this mitigation.

(defun my-suppress-shorthands (orig &rest args)
  "Call ORIG with ARGS while binding `read-symbol-shorthands' to nil.
This acts as advice to prevent arbitrary code execution via symbol shorthands
during unsafe operations like interning symbols on file open."
  (let (read-symbol-shorthands)
    (apply orig args)))

(when (< emacs-major-version 32)
  (with-eval-after-load 'vc-hooks
    (advice-add 'vc-find-backend-function :around #'my-suppress-shorthands))

  (with-eval-after-load 'cc-fonts
    (advice-add 'c-compose-keywords-list :around #'my-suppress-shorthands)))

;;; Load: mod-misc2.el (optional)

(defun my-load-mod-misc2 ()
  "Load `mod-misc2' after initialization."
  (require 'mod-misc2 nil t))

(unless noninteractive
  ;; Optional
  (add-hook 'after-init-hook #'my-load-mod-misc2))

;;; Other modules

(unless noninteractive
  (with-eval-after-load 'evil
    (with-eval-after-load 'evil-collection
      (require 'my-config-evil))))

(setq
 ;; Automatically resizes all windows proportionally when splitting or deleting
 ;; a window. This prevents new windows from taking all the space from the
 ;; current window, maintaining a balanced layout across your frame.
 ;; window-combination-resize t

 ;; Disable displaying a bookmark icon on the fringe. Removing this icon reduces
 ;; visual clutter in the margins, especially if you use bookmarks frequently and
 ;; prefer a minimalist interface.
 ;; TODO minimal-emacs?
 bookmark-fringe-mark nil

 ;; t is bad for accessibility HTML email in dark themes. Disabling custom
 ;; colors in HTML rendering ensures the text uses your active theme's colors,
 ;; preventing unreadable situations like dark text on a dark background.
 ;; shr-use-colors nil

 ;; Use `variable-pitch-mode' instead. Disabling custom fonts ensures HTML
 ;; documents do not override your preferred Emacs typography, maintaining a
 ;; consistent reading experience.
 ;; shr-use-fonts nil

 ;; (setq lazy-count-prefix-format "(%s/%s) ")

 ;; Prevents isearch from stubbornly freezing at the end of a buffer match before
 ;; wrapping. It keeps navigation continuous and allows you to use standard
 ;; scrolling actions while remaining inside a search block.
 isearch-wrap-pause 'no
 isearch-allow-scroll 'unlimited

 ;; When stepping through search results, pressing the up or down arrow normally
 ;; interrupts the search. This setting allows directional keys to automatically
 ;; reverse or advance the search direction.
 isearch-motion-changes-direction t

 ;; TODO minimal-emacs
 ;; Adds an explicit count of matches (e.g., [3/12]) directly into your
 ;; minibuffer search line, exactly like modern text editors or web browsers.
 isearch-lazy-count t
 lazy-count-suffix-format " (%s/%s)"

 ;; (setq isearch-allow-motion t)
 resize-mini-windows t

 ;; (setq switch-to-buffer-obey-display-actions nil)

 ;; also useful for org
 imenu-max-items 30)

;; (setq lazy-highlight-initial-delay 0.5)

;; (ls-lisp-use-insert-directory-program nil)
;; (ls-lisp-use-insert-directory-program t)      ;; use external ls

;; (setq fit-window-to-buffer-horizontally t)

;; Prevent version control async commands (like "git pull --stat") from popping
;; up new windows when upgrading Emacs packages. This works by temporarily
;; setting the internal vc-dispatcher variable 'vc--inhibit-async-window' to t
;; strictly during the execution of package upgrade commands.

(defvar vc--inhibit-async-window)
(defun my-inhibit-vc-async-window-around-advice (orig-fun &rest args)
  "Inhibit VC async windows during package upgrades.
ORIG-FUN is the original upgrade function, and ARGS are its arguments."
  (let ((vc--inhibit-async-window t))
    (apply orig-fun args)))

;; Apply the advice to the built-in package and package-vc upgrade commands.
(with-eval-after-load 'package
  (advice-add 'package-upgrade :around #'my-inhibit-vc-async-window-around-advice)
  (advice-add 'package-upgrade-all :around #'my-inhibit-vc-async-window-around-advice))

(with-eval-after-load 'package-vc
  (advice-add 'package-vc-upgrade :around #'my-inhibit-vc-async-window-around-advice)
  (advice-add 'package-vc-upgrade-all :around #'my-inhibit-vc-async-window-around-advice))

;;; evil matchit

;; Forces evil-matchit to prioritize the native `evil-jump-item' logic (which
;; handles standard delimiters like braces and parenthesis) before attempting
;; to match keywords or tags defined in matchit plugins.
(setq evilmi-always-simple-jump t)

(defvar lightemacs--evil-matchit-rules-configured nil
  "Non-nil after the custom evil-matchit rules have been registered.")

(defun my-enable-evil-matchit-mode ()
  "Register custom rules once and enable `evil-matchit-mode' in this buffer."
  (require 'le-evil-matchit)
  (unless lightemacs--evil-matchit-rules-configured
    (setq lightemacs--evil-matchit-rules-configured t)
    (if (fboundp 'evilmi-load-plugin-rules)
        (when (fboundp 'evilmi-load-plugin-rules)
          (evilmi-load-plugin-rules '(cmake-ts-mode) '(cmake))
          (evilmi-load-plugin-rules '(c-ts-mode c++-ts-mode) '(c simple))

          ;; TODO unbalanced parenthesis that happen in .bashrc (jc-dotfiles)
          ;; # evilmi BUG here: place the cursor on { and press %
          ;; _jc_better_cd() {
          (evilmi-load-plugin-rules '(bash-ts-mode) '(simple sh))

          ;; (evilmi-load-plugin-rules '(cmake-ts-mode) '(simple cmake))
          ;; (evilmi-load-plugin-rules '(c-ts-mode c++-ts-mode) '(simple c))

          (evilmi-load-plugin-rules '(css-ts-mode) '(simple))
          (evilmi-load-plugin-rules '(php-ts-mode) '(simple template html))
          (evilmi-load-plugin-rules '(lua-ts-mode) '(simple script))
          (evilmi-load-plugin-rules '(python-ts-mode) '(simple python))
          (evilmi-load-plugin-rules '(yaml-ts-mode) '(simple yaml))

          ;; Loads the 'simple' plugin before the 'sh' plugin. The 'simple'
          ;; plugin handles basic text matching for brackets and quotes. Placing
          ;; it first ensures that [ ] pairs are matched immediately, preventing
          ;; the 'sh' plugin from incorrectly interpreting them as part of the
          ;; if/fi control flow structure.
          ;; (evilmi-load-plugin-rules '(bash-ts-mode) '(simple sh))
          )
      (error "Undefined: `evilmi-load-plugin-rules'")))

  (if (fboundp 'evil-matchit-mode)
      (evil-matchit-mode 1)
    (error "Undefined: `evil-matchit-mode'")))

(dolist (hook '(js-mode-hook
                json-mode-hook
                js2-mode-hook
                js3-mode-hook
                javascript-mode-hook
                js-ts-mode-hook
                rjsx-mode-hook
                js2-jsx-mode-hook
                react-mode-hook
                typescript-mode-hook
                typescript-tsx-mode-hook
                typescript-ts-mode-hook
                tsx-ts-mode-hook

                cmake-mode-hook
                cmake-ts-mode-hook

                css-ts-mode-hook
                css-mode-hook
                less-mode-hook
                scss-mode-hook

                diff-mode-hook

                java-mode-hook
                perl-mode-hook
                cperl-mode-hook
                go-mode-hook

                web-mode-hook
                html-mode-hook
                nxml-mode-hook
                nxhtml-mode-hook
                sgml-mode-hook
                php-mode-hook
                php-ts-mode-hook
                message-mode-hook
                mhtml-mode-hook

                org-mode-hook

                lua-mode-hook
                lua-ts-mode-hook

                python-mode-hook
                python-ts-mode-hook

                yaml-mode-hook
                yaml-ts-mode-hook

                c-ts-mode-hook
                c++-ts-mode-hook
                c-mode-hook
                c++-mode-hook

                sh-mode-hook
                bash-ts-mode-hook))
  (add-hook hook #'my-enable-evil-matchit-mode))

;; TODO unbalanced parenthesis that happen in .bashrc (jc-dotfiles)
;; # evilmi BUG here: place the cursor on { and press %
;; (defun my/evilmi-jump-items-around (orig-fn &rest args)
;;   "Advice to use `evil-jump-item' for ()[]{} and `evilmi-jump-items' otherwise."
;;   (let ((char (char-after)))
;;     (if (and char (member char '(?\( ?\) ?\[ ?\] ?\{ ?\})))
;;         (evil-jump-item)
;;       (apply orig-fn args))))
;; (advice-add 'evilmi-jump-items :around #'my/evilmi-jump-items-around)

;;; compile-angel timer (test)

;; (defun my-disable-compile-angel-after-delay ()
;;   "Disable `compile-angel-on-load-mode' 60 seconds after Emacs startup."
;;   (run-at-time
;;    (* 30 60) nil
;;    (lambda ()
;;      (when (bound-and-true-p compile-angel-on-load-mode)
;;        (when (fboundp 'compile-angel-on-load-mode)
;;          (compile-angel-on-load-mode -1)
;;          (let ((inhibit-message t))
;;            (message "compile-angel-on-load-mode disabled after 60 seconds")))))))
;;
;; ;; Activate the timer at startup
;; (add-hook 'emacs-startup-hook #'my-disable-compile-angel-after-delay)

;;; compile-angel on save local hooks

;; TODO lightemacs target hooks
;; (with-eval-after-load 'le-compile-angel
;;   (add-hook 'lightemacs-after-init-hook 'compile-angel-on-save-mode))

;;; compile-angel function report

;; TODO: Useless?
;; (defun compile-angel--get-list-non-native-compiled-functions ()
;;   "Return a list of loaded Elisp function symbols that are not natively compiled."
;;   (let (result)
;;     (mapatoms
;;      (lambda (sym)
;;        (when (and (fboundp sym)
;;                   (functionp sym))
;;          (let ((def (symbol-function sym)))
;;            (when (and (not (eq (car-safe def) 'autoload))
;;                       (not (subr-primitive-p def))
;;                       (if (fboundp 'subr-native-elisp-p)
;;                           (not (subr-native-elisp-p def))
;;                         t))
;;              (push sym result))))))
;;     (sort result #'string-lessp)))

;; TODO add to compile angel
(defun compile-angel--get-list-non-native-compiled-functions ()
  "Return a list of loaded Elisp function symbols that are not natively compiled."
  (let (result)
    (mapatoms
     (lambda (sym)
       (when (and (fboundp sym)
                  (functionp sym))
         (let ((sym-name (symbol-name sym))
               (def (indirect-function sym))) ; Resolve aliases to their true definition
           (when (and def
                      ;; Filter out generalized variable setters and runtime dynamically generated function patterns
                      (not (string-match-p "\\`\\(?:(setf \\|vterm-send-\\|orgtbl-hijacker-command-\\|recentf-open-most-recent-file-\\)" sym-name))
                      ;; Filter out macros and autoload stubs
                      (not (eq (car-safe def) 'autoload))
                      (not (eq (car-safe def) 'macro))
                      ;; Filter out C primitives
                      (not (subr-primitive-p def))
                      ;; Verify native compilation status status
                      (if (fboundp 'subr-native-elisp-p)
                          (not (subr-native-elisp-p def))
                        t))
             (push sym result))))))
    (sort result #'string-lessp)))

;;;###autoload
;; TODO compile angel?
(defun compile-angel-report-functions ()
  "Create a buffer listing all loaded Elisp functions that are not native compiled."
  (interactive)
  (with-current-buffer (get-buffer-create "*compile-angel:functions-report*")
    (let ((inhibit-read-only t))
      (read-only-mode 1)
      (erase-buffer)
      (insert "Non-natively compiled functions:\n")
      (insert "--------------------------------\n\n")
      (goto-char (point-min))

      (pop-to-buffer (current-buffer))

      (save-excursion
        (goto-char (point-max))
        (let ((count 0))
          (dolist (func (compile-angel--get-list-non-native-compiled-functions))
            (setq count (1+ count))
            (insert (format "- %s\n" func)))

          (if (= count 0)
              (insert "(All loaded Elisp functions have been natively compiled.)")
            (insert (format
                     "\n(%s function%s %s NOT successfully natively compiled.)"
                     count
                     (if (< count 2) "" "s")
                     (if (< count 2) "was" "were")))))))))

;;; Disable pulse

;; If you do not want pulse highlighting anywhere in Emacs, set pulse-flag to
;; nil (or 'never when using customize-option / defcustom semantics):
(setq pulse-flag 'never)

;; (with-eval-after-load 'xref
;;   (remove-hook 'xref-after-jump-hook #'xref-pulse-momentarily)
;;   (remove-hook 'xref-after-return-hook #'xref-pulse-momentarily))

;;; testing: consult

(add-hook 'embark-collect-mode-hook
          (lambda () (setq truncate-lines nil)))

;;; testing

;; Why it is useful: This prevents switch-to-prev-buffer (and previous-buffer)
;; from landing on buffers that are currently visible in other windows on your
;; frame. When you cycle through buffers in your active window, it skips
;; straight to your recent file history rather than jumping to a duplicate view
;; of a buffer you are already looking at elsewhere on your screen.
;; (setq switch-to-prev-buffer-skip 'visible)

;; A custom function or a list of criteria to tailor what gets skipped. For
;; example, if you want to skip visible buffers plus specific technical buffers
;; (like *Messages* or *scratch*), you can pass a lambda:
;; (defun wizard-switch-to-prev-buffer-skip-p (window buffer _bury-or-kill)
;;   "Skip BUFFER if visible, starts with *, or matches utility major modes."
;;   (let* ((target-frame (if window
;;                            (window-frame window)
;;                          (selected-frame)))
;;          (buf-name (buffer-name buffer))
;;          (buf-mode (buffer-local-value 'major-mode buffer)))
;;     (or (get-buffer-window buffer target-frame)
;;         (string-match-p "^\\*" buf-name)
;;         (memq buf-mode '(grep-mode
;;                          compilation-mode
;;                          embark-collect-mode
;;                          embark-live-mode)))))
;;
;; (setq switch-to-prev-buffer-skip #'wizard-switch-to-prev-buffer-skip-p)

;; (setq switch-to-prev-buffer-skip 'this)
;; (setq switch-to-prev-buffer-skip-regexp "^\\*")

(setq epa-armor t)

;; TODO light?
;; (setq-default eldoc-documentation-function 'eldoc-documentation-default)

;; Apply to all future frames, including emacsclient frames
(add-to-list 'default-frame-alist '(wait-for-wm . nil))

;; Apply immediately to the startup frame if a GUI frame exists
(when (display-graphic-p)
  (modify-frame-parameters nil '((wait-for-wm . nil))))

(setq message-truncate-lines t)

(with-eval-after-load 'so-long
  ;; Emacs 29+ display engine is optimized for truncated lines. Override
  ;; so-long's legacy default which forces expensive line wrapping.
  (setf (alist-get 'truncate-lines so-long-variable-overrides nil t) nil)

  ;; By default, `so-long-mode' disables `line-move-visual', forcing the arrow
  ;; keys to navigate by logical lines rather than visual screen lines. While
  ;; this prevents layout calculation lag on massive wrapped lines, it changes
  ;; the default movement behavior you might expect.
  (setf (alist-get 'line-move-visual so-long-variable-overrides nil t) nil)

  ;; Autocompletion & Snippets
  ;; corfu-mode
  ;; corfu-popupinfo-mode
  ;; yas-minor-mode
  (dolist (mode '(;; Structural Editing and Parenthesis Matching
                  wizard-hl-todo-local-mode))
    (add-to-list 'so-long-minor-modes mode t)))

;; Lower the threshold to catch minified files earlier. The default is 10,000
;; bytes, but external linters and parsers can choke much earlier.
(setq so-long-threshold 6000)

;; (setq jit-lock-defer-time 0)

;; Fix bug caused by double buffering in daemon mode
;; TODO patch?
;; (when (daemonp)
;;   (add-to-list 'default-frame-alist '(inhibit-double-buffering . t)))

;; Whether to use the toolkit to display tooltips.
(setq x-gtk-use-system-tooltips nil)

(setq auto-revert-avoid-polling t)

;; TODO: recently removed
;; dired-dwim-target t  ; Propose a target for intelligent moving/copying

;; Disable macro set definition
(global-set-key (kbd "C-x e") 'ignore)

(setq save-silently t
      ;; Warns about undefined commands in the prompt (Emacs 29.1)
      shell-highlight-undef-enable t
      ;; Automatically cleans up dead shell buffers (Emacs 29.1)
      shell-kill-buffer-on-exit t
      ;; completion-styles '(partial-completion flex initials)
      completions-format 'one-column
      completions-max-height 20
      completion-show-help nil
      completion-show-inline-help nil
      icomplete-separator "\n"
      icomplete-delay-completions-threshold 0
      icomplete-compute-delay 0
      icomplete-prospects-height 10
      icomplete-hide-common-prefix nil
      icomplete-with-completion-tables t
      icomplete-show-matches-on-no-input t
      icomplete-max-delay-chars 0
      icomplete-tidy-shadowed-file-names t
      icomplete-scroll t
      icomplete-in-buffer t
      completion-auto-select nil  ; Alternative: 'second-tab
      completions-detailed t
      completions-group t
      completions-group-sort 'alphabetical)
;; (setq icomplete-vertical-in-buffer-adjust-list t)
;; (setq icomplete-vertical-prospects-height (/ (frame-height) 5))
;; (setq icomplete-vertical-render-prefix-indicator t)
;; (setq icomplete-vertical-selected-prefix-indicator   " @ ")
;; (setq icomplete-vertical-unselected-prefix-indicator "   ")

;; The benefit of visual-order-cursor-movement t is that when editing text
;; containing both left-to-right and right-to-left scripts, cursor
;; movement aligns with how the text is visually presented on the screen.
;; This means pressing C-f moves the cursor to the character visually to
;; the right, and C-b moves it to the character visually to the left,
;; regardless of the underlying logical (buffer) order. It provides a
;; navigation model that matches human reading habits in mixed-script
;; documents, reducing cognitive load and making cursor movement
;; predictable in visually complex bidirectional contexts.
;;
;; NOTE: Setting visual-order-cursor-movement to t forces Emacs to do extra
;; computational work every time you move the cursor.
;; (setq visual-order-cursor-movement nil)

(setq
 ;; C-x =
 ;; What it does: When you press C-x = (what-cursor-position), Emacs displays
 ;; technical details about the character under the point in the echo area.
 ;; Setting this to t appends the official, full Unicode name of the character to
 ;; that string. Verdict: Nice to have, but unnecessary. If you are tracking down
 ;; weird invisible spacing bugs or non-ASCII quotes (like ' vs '), it helps.
 ;; Otherwise, it just adds verbosity to the echo line.
 what-cursor-show-names t

 ;; TODO lightemacs?
 ;; Test it first
 help-enable-variable-value-editing t

 ;; Automatically enable ANSI color support in compilation buffers
 ;; by parsing and applying ANSI escape sequences during output filtering.
 ;; TODO compare with the minimal-emacs hook
 ;; ansi-color-for-compilation-mode t

 ;; This variable specifies a function for splitting a window, in order
 ;; to make a new window for displaying a buffer. It is used by the
 ;; display-buffer-pop-up-window action function to actually split the
 ;; window.  The value must be a function that takes one argument, a
 ;; window, and returns either a new window (which will be used to
 ;; display the desired buffer) or nil (which means the splitting
 ;; failed). The default value is split-window-sensibly, which is
 ;; documented next.
 ;; split-window-preferred-function nil

 ;; electric-quote-comment nil ; Prevent automatic curly quotes in comments
 ;; electric-quote-string nil ; Prevent automatic curly quotes in strings

 diff-add-log-use-relative-names t
 archive-hidden-columns '(Mode Ids Date&Time Ratio)
 archive-alternate-hidden-columns '()
 ;; font-lock-maximum-decoration t
 ;; next-error-message-highlight 'keep
 )

;; TODO minimal-emacs.d README
;; Execute the enclosed code only if Emacs is running in a graphical user
;; interface.
;; (when (display-graphic-p)
;;   ;; Ensure the standard display table is initialized to prevent type errors.
;;   (setq standard-display-table (or standard-display-table (make-display-table)))
;;
;;   ;; Set the window divider to a solid Unicode vertical bar (│).
;;   (set-display-table-slot standard-display-table 'vertical-border ?\u2502)
;;
;;   ;; Set the truncated line indicator to a Unicode rightwards arrow (→).
;;   (set-display-table-slot standard-display-table 'truncation ?\u2192))

;; TODO minimal-emacs?
;; (setq bookmark-watch-bookmark-file 'silent)
;; (setq bookmark-use-annotations nil)
;; (setq bookmark-automatically-show-annotations nil)

;; (setq rainbow-delimiters-max-face-count 5)

;; TODO are these useful?
;; (unless *sys/win32*
;;   (set-selection-coding-system 'utf-8)
;;   (prefer-coding-system 'utf-8)
;;   (set-language-environment "UTF-8")
;;   (set-default-coding-systems 'utf-8)
;;   (set-terminal-coding-system 'utf-8)
;;   (set-keyboard-coding-system 'utf-8)
;;   (setq locale-coding-system 'utf-8))

;; Treat clipboard input as UTF-8 string first, compound text next
;; TODO: add it to minimal-emacs.d

;; (setq read-minibuffer-restore-windows t) ; Emacs 28

;; TODO is eager better?
;; compose is broken. It makes erases the content of the message the help
;; buffer.
;; (setq eldoc-documentation-strategy #'eldoc-documentation-compose)

;; Auto-scroll to bottom only when you type, not when output arrives

;;; Push the current position to the Xref marker stack right before dumb-jump

;;; Send a patch to dumb jump.
;; Push the current position to the Xref marker stack right before dumb-jump
;; calculates a definition search. This guarantees that your original location
;; is saved to the history (allowing you to return via M-,), even if external
;; completion frameworks or incomplete backend metadata interrupt the native
;; Xref history mechanism.

;; (defvar dumb-jump-xref-push-marker-stack t
;;   "Non-nil to push marker stack before dumb-jump definitions lookup.")
;;
;; (with-eval-after-load 'dumb-jump
;;   (cl-defmethod xref-backend-definitions :before ((_backend (eql dumb-jump))
;;                                                   _identifier)
;;     (when (and dumb-jump-xref-push-marker-stack
;;                (fboundp 'xref-push-marker-stack))
;;       (xref-push-marker-stack))))

(setq
 ;; Leaves the cursor at the end of the newly duplicated text block.
 ;; both are Emacs 29
 ;; duplicate-line-final-position -1
 ;; duplicate-region-final-position -1

 ;; NOTE disabled recently
 ;;
 ;; Emacs packages are very verbose. Language servers, version control
 ;; operations, and background linters (like Flymake) constantly print to the
 ;; *Messages* buffer.
 ;;
 ;; The Real Benefit: If you run Emacs as a daemon or keep it open for days, the
 ;; default 1000-line limit is overwritten quickly. If you experience a sudden UI
 ;; freeze or a package fails silently, a limit of 16384 ensures the error trace
 ;; from three hours ago is still there for you to read. It turns your log into a
 ;; reliable diagnostic tool instead of a fleeting ticker.
 ;;
 ;; Set by minimal-emacs.d
 ;; message-log-max 16384

 ;; Emacs drops a mark in the global ring every time you jump across files, such
 ;; as when using xref-find-definitions to trace Python or Elisp functions.
 ;;
 ;; The Real Benefit: If you are exploring a large codebase and following a call
 ;; stack through a dozen files, the default limit of 16 means your earliest
 ;; marks are erased. A limit of 512 turns your global mark ring into an infinite
 ;; "back button" for your entire project. You can pop the mark continuously to
 ;; retrace your steps and return to your exact starting point, regardless of how
 ;; many files you visited.
 global-mark-ring-max 256

 ;; In Emacs, almost every deletion command (such as killing a word, killing a
 ;; line, or deleting a sentence) saves the text to the clipboard history.
 ;;
 ;; The Real Benefit: If you copy a block of code to paste elsewhere, but then
 ;; delete 70 individual lines to clean up a buffer, the default limit of 60 will
 ;; push your copied code out of memory before you can paste it. A limit of 1024
 ;; prevents this data loss. It allows you to use completion frameworks to search
 ;; for text you cut hours ago, treating your clipboard as a safe, long-term
 ;; scratchpad rather than a fragile queue.
 kill-ring-max 240
 mark-ring-max 32

 ;; If this variable is t, splitting a window tries to get the space
 ;; proportionally from all windows in the same combination.  This also
 ;; allows splitting a window that is otherwise too small or of fixed size.
 ;; Resizing and deleting a window proportionally resize all windows in the
 ;; same combination.
 ;;
 ;; Emacs can balance window sizes automatically, but you can turn this behavior
 ;; off by setting even-window-sizes to nil: This prevents Emacs from resizing
 ;; existing windows to match the size of a new split window.
 even-window-sizes 'height-only

 ;; Use completion in the minibuffer instead of definitions buffer for faster
 ;; navigation without managing extra windows
 ;; xref-show-definitions-function #'xref-show-definitions-completing-read

 ;; Show references in a separate buffer, this is more convenient especially in
 ;; big codebases to keep search results persistent and organized
 ;; xref-show-xrefs-function #'xref-show-definitions-buffer

 ;; Deletes all contiguous whitespace characters at once, preventing repeated
 ;; backspace presses.
 ;;
 ;; 'hungry' deletes all consecutive whitespace characters at once
 ;; Alternatives is: 'all (remove all consecutive whitespace characters, even newlines).
 ;; backward-delete-char-untabify-method 'hungry

 ;; Prevent prompting for identifier when running xref-find-* commands,
 ;; including xref-find-references, which enables faster navigation to all
 ;; usages of the symbol at point without manual input
 ;;
 ;; Default: (not xref-find-definitions xref-find-definitions-other-window
 ;; xref-find-definitions-other-frame)
 ;;
 ;; The Problem: When you place your cursor over a function and press M-?
 ;; (xref-find-references), vanilla Emacs stops and prompts you in the
 ;; minibuffer: Find references for: [Function Name]. You have to press RET to
 ;; confirm, adding an unnecessary keystroke to a highly repetitive action.
 ;;
 ;; Why it has no tradeoff: It makes code navigation immediate. If you ever need
 ;; to search for a symbol that is not under your cursor, you can simply call
 ;; the command with a prefix argument (C-u M-?), and Emacs will prompt you
 ;; normally.
 ;; TODO: minimal-emacs.d
 xref-prompt-for-identifier
 '(not xref-find-definitions
       xref-find-definitions-other-window
       xref-find-definitions-other-frame
       ;; This adds the following This setting skips the redundant prompt asking
       ;; you to confirm the identifier under the cursor, making code navigation
       ;; immediate.
       xref-find-references))

;; Kills the entire line plus the newline character
;; kills the entire line plus the newline
;; (setq kill-whole-line t)

;; Decrease verbosity and use faster connection methods
;; (setq tramp-verbose 2)
;; (setq tramp-use-connection-share t)
;; (setq tramp-use-scp-direct-remote-copying t)

;; TODO: package-upgrade
(defun my-enable-package-review-policy ()
  "Enable package review policy."
  (setq ; package-review-policy t
   package-review-diff-command '("git" "--no-pager" "diff"
                                 "--no-ext-diff"
                                 "--no-index"
                                 "--color=never"
                                 "--diff-filter=d")))

(add-hook 'after-init-hook #'my-enable-package-review-policy)

(setq-default search-invisible nil)

;; Enable automatic buffer refresh when VC-controlled files change externally.
;; (setq auto-revert-check-vc-info t)

;;; completion preview

;; Completion preview displays only one suggestion at a time.

;; (setq completion-preview-commands '(self-insert-command
;;                                     insert-char
;;                                     analyze-text-conversion
;;                                     completion-preview-insert-word))
;; (setq completion-preview-exact-match-only nil)
;; (setq completion-preview-idle-delay 0.3)
;; (setq completion-preview-ignore-case t)
;; (setq completion-preview-minimum-symbol-length 2)
;; (setq completion-preview-sort-function #'identity)
;;
;; (global-completion-preview-mode 1)

;;; comint

(setq comint-input-ring-size 600)

;; Expands history commands like !! or !$ before execution
(setq-default comint-input-autoexpand 'input)

;; Prevent duplicates in your shell history
(setq comint-input-ignoredups t)

;; init.el sets (setq comint-buffer-maximum-size 4096), but it does not actually
;; enable the truncation mechanism. If your terminal buffer is based on comint
;; (like M-x shell), an infinitely growing buffer will eventually freeze the
;; editor. Add this conditional logic to the bottom of your function:

;; `init.el` sets a maximum comint buffer size, but the truncation hook must
;; be explicitly added to enforce it.
;; Performance benefit: Prevents the buffer from growing infinitely. Keeping
;; the line count strictly below 4096 ensures the display engine and garbage
;; collector never have to parse massive, monolithic blocks of terminal history.
;; TODO
;; (when (derived-mode-p 'comint-mode)
;;   (add-hook 'comint-output-filter-functions #'comint-truncate-buffer nil t))

;; (autoload 'comint-truncate-buffer "comint" nil t)
;; (add-hook 'compilation-filter-hook 'comint-truncate-buffer)

;; (setq comint-completion-autolist t)
;; (setq comint-input-ignoredups t)

;;; Compilation settings

;; (with-eval-after-load 'compile
;;   (add-to-list 'compilation-environment "TERM=xterm-256color"))

;; Sets the scroll margin in *compilation*: When compilation-scroll-output is
;; active or when you jump between errors, Emacs keeps 10 lines of context above
;; the matched error line instead of scrolling the error all the way to the very
;; top edge of the window.
;;
;; Preserves multi-line diagnostic headers: Compilers like GCC, Clang, Rust, and
;; Python tracebacks often print the file path, function signature, or call
;; frame a few lines above the actual error: line. Keeping 10 lines visible lets
;; you read that header context without manually scrolling up.
;;
;; Pairs with compilation-window-height: If your compilation window is 12 lines
;; tall (compilation-window-height 12), setting compilation-context-lines to 10
;; pins the active error near the very bottom of the window (leaving 10 lines
;; above it and ~1-2 lines below it). If you want to see both the header above
;; and the code snippet/caret (^) printed below the error line, a value around 4
;; to 6 works better with a 12-line window.
(setq compilation-context-lines 10)

;; Prevents re-visiting already inspected errors: When stepping through
;; diagnostics with next-error (M-g n) or previous-error (M-g p), Emacs skips
;; any error or warning location you have already jumped to.
(setq compilation-skip-visited t)

;; Sets a compact, predictable window size: Forces the *compilation* split
;; window to open at exactly 12 lines tall instead of splitting the frame 50/50.
;;
;; Preserves code visibility: Leaves most of your screen dedicated to your
;; source buffer while showing enough lines to read compiler errors, stack
;; traces, or command output.
;;
;; Interaction with display-buffer-alist: Keep in mind that if you also
;; configure window-height inside display-buffer-alist (such as (window-height .
;; 0.25) or (window-height . 12)), display-buffer-alist takes precedence over
;; compilation-window-height. Use one or the other so they do not conflict.
(setq compilation-window-height 12)

;; Speed up compilation output
(setq compilation-max-output-line-length nil)

;; Skip warnings when jumping with `next-error` (`M-g n` / `M-n`)
;; 0 = info/notes, 1 = warnings, 2 = errors only
(setq compilation-skip-threshold 2)

;;; Compilation

(defun my-compilation-close-window (buffer status)
  "Close BUFFER window on success unless it is selected."
  (when (string-match-p "^finished" status)
    (run-at-time
     "2 sec" nil
     (lambda ()
       (let ((comp-win (get-buffer-window buffer)))
         (when (and comp-win
                    (not (eq comp-win (selected-window))))
           (delete-window comp-win)))))))

(add-hook 'compilation-finish-functions #'my-compilation-close-window)

;;; Compilation: Silence echo area

(defun my-suppress-compilation-exit-message (orig-fn process-status exit-status msg)
  "Silence echo-area exit message when compilation buffer is visible."
  (let ((inhibit-message (if (get-buffer-window (current-buffer) t)
                             t
                           inhibit-message)))
    (funcall orig-fn process-status exit-status msg)))

(advice-add 'compilation-handle-exit :around #'my-suppress-compilation-exit-message)


;;; Disabled defaults

;; Truncate the compilation buffer to avoid excessive memory use by limiting
;; its size.
;; TODO minimal emacs.d

(with-eval-after-load 'savehist
  (add-to-list 'savehist-additional-variables 'compile-history))

(unless noninteractive
  ;; Explicitly tell Emacs to split the window at the bottom for compilation
  (add-to-list 'display-buffer-alist
               '("^\\*compilation\\*$"
                 (display-buffer-in-direction)
                 (direction . bottom)
                 (window-height . 0.2))))

(setq compile-command "pathaction -t install .")

;; When you initiate a compilation or a Git commit, Emacs prompts you to save
;; every modified buffer across all active directories. This restricts the save
;; prompt strictly to files belonging to the current project root.
;; TODO
;; (setq save-some-buffers-default-predicate #'save-some-buffers-root)

;; (setq completions-sort (if (>= emacs-major-version 30) 'historical 'alphabetical))
;; (setq completions-sort nil)

;; (tramp-show-ad-hoc-proxies t)
;; (remote-file-name-access-timeout 10 "Timeout when restoring session with remote file. In seconds")

;; (setq lazy-highlight-cleanup nil)
;; (setq lazy-highlight-max-at-a-time nil)
;; (setq lazy-highlight-no-delay-length 2)
;; (setq lazy-highlight-interval 0.0625)

;; (setq
;;  search-whitespace-regexp ".*?"
;;  isearch-yank-on-move 'shift
;;  isearch-repeat-on-direction-change t
;;  )

;; (setq tab-bar-auto-width-min '(10 4))
;; (setq tab-bar-auto-width-max '(50 5))

;; (setq tramp-connection-timeout (* 60 10)) ; seconds

;; It causes scrolling issues in Magit and potentially other modes. Activate it
;; only in specific Emacs modes to avoid these problems.

;; When word-or-paren-or-punct, complete unless the next character is part of a
;; word, parenthesis, or punctuation.

;; (use-package minibuffer
;;   :ensure nil
;;   :demand t
;;   :config
;;   (setq
;;    completion-auto-help 'always
;;    completion-flex-nospace nil
;;    completions-header-format nil
;;    completions-highlight-face 'completions-highlight
;;    enable-recursive-minibuffers t
;;    completions-sort 'historical
;;    )
;;   :bind (:map minibuffer-local-map
;;               ("C-p" . minibuffer-previous-completion)
;;               ("C-n" . minibuffer-next-completion))
;;   :bind (:map completion-in-region-mode-map
;;               ("C-p" . minibuffer-previous-completion)
;;               ("C-n" . minibuffer-next-completion)
;;               ("RET" . minibuffer-choose-completion)))

;; Info-fontify-maximum-menu-size t
;; grep-use-headings t
;; next-error-message-highlight 'keep
;; smiley-style t
;; tar-mode-show-date t
;; tramp-allow-unsafe-temporary-files t
;; visual-order-cursor-movement t
;; view-read-only t

;; TODO: minimal emacs?


;; (setq completion-auto-help t)
;; (setq completion-cycle-threshold nil)

;; (setq
;;  ;; Non-nil means automatically provide help for invalid completion input.
;;  completion-auto-help nil
;;  ;; Non-nil means show help message in *Completions* buffer.
;;  ;; completion-cycle-threshold t
;;  ;; completion-pcm-complete-word-inserts-delimiters t
;;  ;; completion-category-defaults nil
;;  ;; completion-flex-nospace nil
;;  )
;;

;; (setq completions-header-format (propertize "%s candidates:\n" 'face 'bold-italic))
;; (setq completions-highlight-face 'completions-highlight)
;; (setq minibuffer-completion-auto-choose t)
;; (setq completions-sort 'historical)


;; browse-url-firefox-new-window-is-tab t
;; comint-history-isearch 'dwim

;; (setq shell-font-lock-keywords
;;       '(("[ \t]\\([+-][^ \t\n]+\\)" 1 font-lock-builtin-face)
;;         ("^[^ \t\n]+:.*" . font-lock-string-face)
;;         ("^\\[[1-9][0-9]*\\]" . font-lock-constant-face)))
;; (setq shell-command-prompt-show-cwd t) ; Emacs 27.1
;; (setq shell-input-autoexpand 'input)

;; (setq shell-has-auto-cd nil) ; Emacs 29.1
;; (setq shell-get-old-input-include-continuation-lines t) ; Emacs 30.1
;; (setq shell-completion-fignore '("~" "#" "%"))

;; Removed from minimal-emacs.d

;; ripgrep

;; (defun my-jump-to-first-compilation-info ()
;;   "Jump to the first occurrence of compilation-info face in the current buffer."
;;   (interactive)
;;   (let ((found nil)
;;         (pos (point-min)))
;;     (save-excursion
;;       (goto-char pos)
;;       (while (and (not found) (< pos (point-max)))
;;         (let ((face-prop (get-text-property pos 'face)))
;;           (when (or (eq face-prop 'compilation-info)
;;                     (and (listp face-prop)
;;                          (memq 'compilation-info face-prop)))
;;             (setq found pos)))
;;         (unless found
;;           (setq pos (next-property-change pos (current-buffer) (point-max))))))
;;     (if found
;;         (progn
;;           (goto-char found)
;;           (message "Jumped to first compilation-info face"))
;;       (message "No compilation-info face found in buffer"))))
;;
;; (add-hook 'grep-mode-hook #'my-jump-to-first-compilation-info)

;; (defun my-next-error-recenter (&rest _args)
;;   "Call `next-error' and recenter the buffer."
;;   (recenter))
;;
;; (advice-add 'next-error :after #'my-next-error-recenter)

;; wgrep/embark export and `compile-goto-error'
;; (setq next-error-recenter nil)

;; TODO: should it be moved to evilcursor?
;; (add-hook 'next-error-hook #'my-next-error-show-all-recenter)

;; New code

;; (setq normal-erase-is-backspace t)

;; (setq org-persist--refresh-gc-lock-timer t) ;; Disable it

;; Why this is the best default:
;; 🧹 Strips clutter: Removes properties that are rarely useful when yanked
;; (e.g., read-only, highlighting, clickable behavior).
;;
;; 🧠 Preserves semantics: Keeps properties like face, display, and composition
;; that affect how the text looks or behaves in modes where that's important
;; (e.g., org-mode, markdown-mode, emacs-lisp-mode).
;;
;; 🛠️ Safe and predictable: Avoids unintended side effects of setting it to t,
;; which may silently break display or behavior in some buffers.
;;
;; Others:
;; - category: Classification tag; not useful when pasted.
;; - field: Used for structured editing; can disrupt input fields.
;; - follow-link: Makes text clickable; unnecessary when yanked.
;; - fontified: Marks text as syntax-highlighted; irrelevant after copy.
;; - font-lock-face: Defines syntax styles; usually cosmetic.
;; - help-echo: Tooltip text; not shown when pasted.
;; - intangible: Prevents cursor entry; breaks editing if preserved.
;; - invisible: Hides text; causes missing content on paste.
;; - keymap: Binds keys to region; not portable.
;; - local-map: Buffer-local keymap; not useful elsewhere.
;; - mouse-face: Mouse hover effect; purely visual.
;; - read-only: Prevents editing; undesirable in pasted text.
;; - yank-handler: Custom paste behavior; not reusable.
;; - face: Font style (bold, color); strip for plain text.
;; - display: Visual replacement (e.g., icons); obscures raw content.
;; - composition: Ligature rendering; not needed in plain copy.
;; - line-prefix: Visual indentation; rarely useful in paste.
;; - wrap-prefix: Line-wrap decoration; cosmetic only.
;; - cursor-sensor-functions: Cursor-triggered actions; irrelevant when yanked.
;; - syntax-table: Syntax hints; unnecessary unless parsing the text.

;; Configure Emacs to ask for confirmation before exiting

;; (customize-set-variable 'completion-cycle-threshold 3)
;; (customize-set-variable 'completion-category-overrides
;;                         '((file (styles . (partial-completion)))))

;;; Misc (previously part of mod-same-window, but not useful for it)

;; (defun lightemacs-user-post-init ()
;;   "User post init."
;;   (my-add-packages-to-load-path))

;; If you hate the "0.5 character" margin you mentioned earlier, be careful.
;; Using window-resize-pixelwise can actually create that half-character look at
;; the bottom of your windows more often, because the window height is no longer
;; forced to be a multiple of your line height.
;; (setq window-resize-pixelwise t)

;; removed
;; (setq tramp-completion-reread-directory-timeout 50)

;; disorienting to track your position when paging down. The default value of 2
;; provides better visual continuity when reading large files.
;; TODO check again

;; removed from minimal-emacs.d
;; (setq savehist-save-minibuffer-history t)
;; (setq window-resize-pixelwise nil)
;; (setq x-stretch-cursor nil)
;; (setq recentf-exclude nil)

;; Disable visual indicators in the fringe for buffer boundaries and empty lines
;; (setq-default indicate-buffer-boundaries nil)
;; (setq-default indicate-empty-lines nil)

;;; user post init

(defun lightemacs-user-post-init ()
  "This function is executed right before loading modules."
  ;; pre early init
  (setq uniquify-buffer-name-style 'reverse
        uniquify-separator "•"

        ;; I find the default prefix for smerge-mode C-c^ cumbersome so I have changed
        ;; it to C-cv
        smerge-command-prefix "\C-xc"
        smerge-diff-buffer-name "*smerge-diff*"
        smerge-refine-shadow-cursor nil
        hs-hide-comments-when-hiding-all nil
        hs-isearch-open t  ;; Open both comments and code
        )

  (unless noninteractive
    (global-set-key (kbd "M-o") 'previous-buffer)
    (global-set-key (kbd "M-i") 'next-buffer)
    ;; (global-set-key (kbd "M-=") 'global-text-scale-adjust)
    ;; (global-set-key (kbd "M-RET") 'toggle-term-tmux)
    ;; (global-set-key (kbd "M-<enter>") 'toggle-term-tmux)
    ;; (global-set-key (kbd "M-<return>") 'toggle-term-tmux)

    (global-set-key (kbd "C--") 'text-scale-decrease)
    (global-set-key (kbd "C-+") 'text-scale-increase)
    (global-set-key (kbd "C-S-k") 'wizard-tab-bar-move-tab-backward)
    (global-set-key (kbd "C-S-j") 'wizard-tab-bar-move-tab-forward)
    (global-set-key (kbd "C-k") 'my-tab-previous)
    (global-set-key (kbd "C-j") 'my-tab-next))

  ;; Code folding
  ;; Note: html-mode usually relies on specialized packages like sgml-mode or web-mode folding

  ;; (add-hook 'web-mode-hook 'hs-minor-mode)

  ;; (add-hook 'js-ts-mode-hook 'hs-minor-mode)

  ;; (add-hook 'lisp-interaction-mode-hook #'outline-minor-mode)

  (with-eval-after-load 'le-recentf
    (setq recentf-exclude
          (append recentf-exclude
                  '("^~/\\.bin/"

                    "^~/\\.emacs"
                    "^~/\\.src"
                    "^~/src/forks/"
                    "^~/\\.[a-z-]*-?emacs.d/"
                    "^/opt/local/"

                    ;; Archives and Compressed Files
                    "\\.tar$" "\\.gz$" "\\.zip$" "\\.7z$" "\\.rar$" "\\.xz$" "\\.bz2?$"
                    ;; "\\.tbz2?$" "\\.tgz$" "\\.gzip$"
                    ;; "\\.zpaq$" "\\.lz$" "\\.lrz$" "\\.lzo$" "\\.lzma$"
                    ;; "\\.shar$" "\\.kgb$" "\\.Z$" "\\.zst$"
                    ;; "\\.tzst$" "\\.lz4$" "\\.br$" "\\.cpio$" "\\.cab$" "\\.arj$"
                    ;; "\\.lzh$" "\\.lha$"

                    ;; Packages, Images, and Ecosystem Archives
                    ;; "\\.deb$" "\\.rpm$" "\\.apk$" "\\.dmg$" "\\.iso$"
                    ;; "\\.jar$" "\\.war$" "\\.ear$" "\\.whl$"

                    ;; Images and Media
                    "\\.\\(?:gif\\|svg\\|png\\|jpe?g\\|bmp\\|xpm\\)$"
                    ;; "\\.mkv$" "\\.mp[34]$" "\\.avi$" "\\.wav$"

                    ;; Exclude OS temporary directories
                    "^/tmp/"
                    "^/var/tmp/"

                    "/elpa/.*\\'"
                    "/tramp.*\\'"
                    "/ssh\\(x\\)?:"

                    ;; Exclude local bypass and root
                    ;; "^/\\(?:su\\|sudo\\)?:"

                    ;; Version Control (keeps out COMMIT_EDITMSG, MERGE_MSG,
                    ;; etc.)
                    "/\\.git/.*\\'"
                    ;; "/\\.hg/.*\\'"
                    ;; "/\\.svn/.*\\'"

                    ;; Emacs cache files
                    ;; "/recentf\\'"   ; Don't track recentf itself
                    ;; "/bookmarks\\'" ; Don't track bookmarks

                    ;; Include
                    ;; "^/usr/include/"
                    ;; "/TAGS\\'"
                    ;; "/GTAGS\\'"
                    ;; "/GRAGS\\'"
                    ;; "/GPATH$\\'"

                    ;; "/\\.loaddefs\\.elc?\\'"
                    ;; "-autoloads\\.el$"
                    ;; "autoload\\.el$"

                    ;; "/\\.cache/"
                    ;; "/\\.git/"
                    ;; "/\\.svn/"

                    ;; "emacs/src/"
                    ;; "/usr/share/emacs/"
                    ;; "/usr/local/share/emacs/"

                    ;; Exclude all remote files (prevents TRAMP hangs)
                    ;; #'file-remote-p

                    ;; binary
                    ;; "\\.docx?$"
                    ;; "\\.xlsx?$"
                    ;; sub-titles
                    ;; "\\.sub$"
                    ;; "\\.srt$"
                    ;; "\\.ass$"

                    ;; "/eln-cache/"

                    ;; TODO add lightemacs dir
                    ;; ".cask"
                    ;; "/G?TAGS$"
                    ;; "\\.?cache"
                    ;; "\\.\\(?:gz\\|gif\\|svg\\|png\\|jpe?g\\|bmp\\|xpm\\)$"
                    ;; "\\.revive$"
                    ;; "^/ssh:"
                    ;; "/persp-confs/"
                    ;; Emacs state/cache files (Fixing the TODO)
                    ;; "url"
                    ;; tramp-file-name-regexp
                    ))))

  (setq
   ;; Global settings (defaults)
   doom-themes-enable-bold t    ; if nil, bold is universally disabled
   doom-themes-enable-italic t  ; if nil, italics is universally disabled

   modus-themes-italic-constructs t
   modus-themes-bold-constructs t
   modus-themes-mixed-fonts nil

   savehist-autosave-interval 650
   tab-bar-history-limit 15

   outline-blank-line t

   vim-tab-bar-update-group-name-function #'(lambda(name) (concat " [" name "] "))

   bufferfile-use-vc t
   ;; bufferfile-delete-switch-to 'previous-buffer
   bufferfile-delete-switch-to 'parent-directory

   grep-use-null-device nil
   grep-use-null-filename-separator nil
   grep-use-headings nil)

  (with-eval-after-load 'le-core-cli-tools
    (setq grep-use-null-device nil
          grep-command-position nil
          grep-command
          ;; Removed: --search-zip
          (concat "rg"
                  ;; Include hidden files
                  " --hidden"
                  ;; Exclude VC
                  " -g !.git -g !.svn -g !.hg"
                  ;; Default
                  " --null --line-buffered --color=never --max-columns=1000"
                  " --path-separator / --smart-case --no-heading"
                  " --with-filename --line-number")
          ;; Synchronize grep-template with the custom ripgrep command defined above.
          ;; The <R> and <F> tokens serve as dynamic placeholders that Emacs replaces
          ;; with the search regular expression and target file patterns at runtime.
          ;; This setup ensures that built-in recursive search utilities like rgrep
          ;; and lgrep automatically inherit the same optimized ripgrep options
          ;; without duplicating the configuration string.
          grep-template (concat grep-command " <R> <F>")))

  (with-eval-after-load 'savehist
    (setq savehist-autosave-interval 650)

    (defvar my-savehist-additional-variables-added nil)

    (unless my-savehist-additional-variables-added
      (setq savehist-additional-variables
            (append
             savehist-additional-variables
             '(;; Record of all interactive commands entered
               command-history

               ;; Preserve jump history (used for C-o / C-i)
               ;; evil-jumps-history

               ;; Custom
               lightemacs-theme-package
               lightemacs-theme-name))
            my-savehist-additional-variables-added t))

    ;; Moved it here because it does not work from :hook
    ;; TODO replace this with easysession or with custom le-theme
    (add-hook 'savehist-mode-hook
              #'(lambda()
                  (when (fboundp 'lightemacs-load-default-theme)
                    (lightemacs-load-default-theme)))))

  (unless noninteractive
    (with-eval-after-load 'icomplete
      (define-key icomplete-minibuffer-map (kbd "RET") 'icomplete-force-complete-and-exit)))

  (setq
   ;; Modify all of them
   ;; ORIGINAL:               "[--!|#%;>*·-‣⁃◦    ]*"
   ;; This prevents fill from adding - to every new line
   adaptive-fill-regexp "[ !|#%;>*·-‣⁃◦ ]*"

   ;; Display the current line and column numbers in the mode line
   ;; Non-nil if searches and matches should ignore case.
   ;; nil means case is significant.
   ;; (setq-default case-fold-search nil)

   persist-text-scale-autosave-interval (* 15 60)
   persist-text-scale-handle-file-renames t)

  (setq-default case-fold-search nil)

  (with-eval-after-load 'eat
    (with-eval-after-load 'evil-collection
      (defun evil-collection-enable-eat-toggle-send-escape ()
        (unless (bound-and-true-p evil-collection-eat-send-escape-to-eat-p)
          ;; Hide "Sending ESC to eat."
          (let ((inhibit-message t))
            (when (fboundp 'evil-collection-eat-toggle-send-escape)
              (evil-collection-eat-toggle-send-escape)))))
      (add-hook 'eat-mode-hook 'evil-collection-enable-eat-toggle-send-escape)))

  (setq epg-gpg-program "gpg2"
        ;; epa-pinentry-mode 'loopback  ;; Obsolete

        epa-file-name-regexp "\\.\\(gpg\\|asc\\)\\(~\\|\\.~[0-9]+~\\)?\\'"

        ;; Manually update the handler alist to recognize the new extension immediately
        file-name-handler-alist
        (cons (cons epa-file-name-regexp #'epa-file-handler)
              file-name-handler-alist))

  ;; Add ( and ) to modes such as yaml-ts-mode
  (defvar original-electric-pair-pairs '((40 . 41)   ;; ( and ) for yaml-ts-mode
                                         (123 . 125) ;; { and } for elisp
                                         ;; (91 . 93) ;; [ and ]
                                         ;; Default:
                                         (34 . 34) ;; Double quote
                                         (8216 . 8217)
                                         (8220 . 8221)))

  ;; comments
  (defvar original-electric-pair-text-pairs '((40 . 41) ;; ( and ) for yaml-ts-mode
                                              (123 . 125) ;; { and } for elisp
                                              (96 . 96) ;; ` and ` for elisp comments (instead of `')
                                              ;; (91 . 93) ;; [ and ]
                                              ;; Default:
                                              (34 . 34) ;; Double quote
                                              (8216 . 8217)
                                              (8220 . 8221)))

  (setq electric-pair-text-pairs original-electric-pair-text-pairs
        electric-pair-pairs original-electric-pair-pairs
        which-key-idle-delay 1.5)

  (with-eval-after-load 'which-key
    (when (bound-and-true-p which-key-buffer-name)
      (add-to-list 'winner-boring-buffers which-key-buffer-name)))

  (with-eval-after-load 'le-aggressive-indent
    (add-hook 'lua-mode-hook 'aggressive-indent-mode))

  ;; Abbrev
  (mapc (lambda (m) (add-hook m #'abbrev-mode))
        '(markdown-mode-hook markdown-ts-mode-hook org-mode-hook))

  (define-abbrev-table 'global-abbrev-table
    '(("ot" "to")
      ("i" "I")))

  (setq user-full-name "user"
        user-mail-address "user@domain.ext"

        ;; This seems to change ediff
        diff-default-read-only t

        ;; (if (fboundp 'fringe-mode) (fringe-mode '20))

        ;; (setq-default fringes-outside-margins t)

        ;; Use reliable file-based syntax highlighting when available and hunk-based
        ;; syntax highlighting otherwise as a fallback.
        ;;
        ;; The Problem: When you look at a diff in Emacs, added lines are strictly
        ;; green and removed lines are strictly red. You lose all of the programming
        ;; language's native syntax highlighting, making the code harder to read.
        ;;
        ;; Why it has no tradeoff: Emacs will apply the correct major mode syntax
        ;; highlighting (like Python or Elisp keywords) inside the diff hunk itself,
        ;; blending the diff colors with your code colors perfectly.
        ;;
        ;; TODO add to minimal-emacs.d?
        ;; diff-font-lock-syntax 'hunk-also
        )

  ;; (setq diff-advance-after-apply-hunk t)

  ;; This sometimes interacts poorly with the undo mechanism
  ;; (setq diff-update-on-the-fly t)

  ;; Set this to nil if you want to do it on demand
  ;; (setq diff-refine nil)

  (when debug-on-error
    ;; TODO le-default config?
    (setq debug-ignored-errors
          (append '("search-failed"
                    "\\`rx ['']\\*\\*[''] range error"
                    search-failed
                    "Sorry, comparison of identical variants is not what I am made for..."
                    file-error
                    invalid-read-syntax
                    "This function supports only emacs-lisp-mode"
                    "Cannot find a suitable checker"
                    "No buffer on this line"
                    "Selecting deleted buffer"
                    "Already at top level of the outline"
                    "This buffer cannot use 'imenu-default-create-index-function'"
                    permission-denied
                    invalid-regexp
                    "Accessing an empty ring"
                    "Negative arg: Cannot reverse as the first operation"
                    "Buffer has not been changed"
                    "Mismatched parenthesis depth"
                    "Mismatched character quotation"
                    "Mismatched comment state:"
                    "Mismatched string state:"
                    outline-before-first-heading
                    "No previous same-level heading"
                    "No following same-level heading"
                    "Last directory"
                    treesit-query-error
                    scan-error
                    "Already at end of element"
                    imenu-unavailable
                    "Bad diff region number")
                  debug-ignored-errors)))

  (add-hook 'embark-collect-mode-hook
            #'(lambda()
                ;; Disable auto-hscroll in embark-collect buffers.
                (setq-local auto-hscroll-mode nil)
                (wizard-hide-truncation-and-continuation-indicators)))

  (add-hook 'text-mode-hook #'(lambda () (setq-local indent-tabs-mode nil)))

  ;; TODO try this
  ;; (when (and (not (daemonp))
  ;;            (not (display-graphic-p)))
  ;;   (xterm-mouse-mode 1))
  ;; (when (< emacs-major-version 31)
  ;;   (add-hook 'tty-setup-hook #'xterm-mouse-mode))

  (unless noninteractive
    ;; (windmove-default-keybindings)

    ;; Conflict with XFCE C-m-h
    (global-unset-key (kbd "C-M-h"))
    (global-unset-key (kbd "C-M-l"))
    ;; (global-set-key [next] #'ignore) ; Page Up
    ;; (global-set-key [prior] #'ignore) ; page Down
    (global-set-key (kbd "M-SPC") #'ignore)  ; Disable cycle spacing
    (global-set-key (kbd "C-SPC") #'ignore)  ; Disable C-SPC mark
    (global-set-key (kbd "<C-prior>") 'my-tab-previous)
    (global-set-key (kbd "<C-next>") 'my-tab-next)
    ;; (global-set-key (kbd "C-?") 'help-command)
    )

  (setq
   ;; Non-nil means show the equivalent keybinding when M-x has one.
   ;; The value can be a length of time to show the message for.
   ;; If the value is non-nil and not a number, we wait 2 seconds.
   suggest-key-bindings nil

   ;; (setq tooltip-resize-echo-area t)
   ;; (setq-default line-spacing 0.05)
   enhanced-evil-paredit-handle-paste t
   confirm-kill-emacs 'y-or-n-p
   history-delete-duplicates t
   widget-image-enable nil
   mode-line-collapse-minor-modes t  ;; Emacs 31
   abbrev-suggest t
   copy-directory-create-symlink t
   echo-keystrokes-help nil ; Emacs 30
   kept-old-versions 15
   kept-new-versions 15

   ;; Shows all options when running apropos. For more info,
   calendar-week-start-day 1

   echo-keystrokes nil  ;; Do not show keystrokes in the mini buffer
   delete-pair-blink-delay 0

   ;; Other things
   tab-bar-close-tab-select 'right
   ;; tab-bar-close-tab-select 'recent
   history-length 200

   ;; testing
   transient-detect-key-conflicts t

   ;; TODO minimal-emacs
   ;; tramp-copy-size-limit (* 2 1024 1024) ; 1mb
   ;; tramp-use-scp-direct-remote-copying t
   ;; tramp-completion-reread-directory-timeout 60

   remote-file-name-inhibit-auto-save t

   ;; TODO: minimal emacs?
   debugger-bury-or-kill 'kill

   ;; (setq tramp-default-remote-shell "/bin/bash")

   ;; (setq byte-compile-warnings
   ;;       '(not
   ;;         ;; free-vars   ;; Using variables not defined with defvar (catches typos)
   ;;         unresolved  ;; Calling functions that aren't defined yet
   ;;         ;; noruntime  ;; Using functions/macros only available at compile-time
   ;;         lexical     ;; Missing "lexical-binding: t" header (the .dir-locals warning)
   ;;         ;; make-local ;; Variables being made buffer-local in potentially odd ways
   ;;         obsolete
   ;;         ))  ;; Use of deprecated functions slated for removal
   )

  (when auto-save-default
    (let ((auto-save-dir (file-name-directory auto-save-list-file-prefix)))
      (unless (file-exists-p auto-save-dir)
        (with-file-modes #o700
          (make-directory auto-save-dir t)))))

  ;;-------------------------------------> BLOCK CHANGE AUTO SAVE PATH

  )

(add-hook 'lightemacs-after-modules-hook #'lightemacs-user-post-init)

;;; Clipboard

(setq
 ;; Many X desktop environments support a feature called the clipboard manager.
 ;; If you exit Emacs while it is the current 'owner' of the clipboard data, and
 ;; there is a clipboard manager running, Emacs transfers the clipboard data to
 ;; the clipboard manager so that it is not lost. In some circumstances, this
 ;; may cause a delay when exiting Emacs; if you wish to prevent Emacs from
 ;; transferring data to the clipboard manager, change the variable
 ;; x-select-enable-clipboard-manager to nil.
 x-select-enable-clipboard-manager nil

 ;; TODO light or minimal emacs?
 select-active-regions nil

 ;; Reduce wait time for X server selections to 100 milliseconds to prevent UI
 ;; freezes during selection requests because X waits
 x-selection-timeout 100)

;; Plain Text Pasting (Fixing "Org-Mode Bleed")
;;
;; Copying text from an Org buffer often results in unwanted colors,
;; backgrounds, or text weights bleeding into the destination buffer.
;;
;; By default, vanilla Emacs preserves explicit text formatting (face
;; properties) when copying and pasting to support rich-text environments.
;; While standard syntax highlighting (font-lock-face) is automatically
;; stripped, modes like org-mode rely heavily on the face property for their
;; visual styling.
;;
;; Benefits of (push 'face yank-excluded-properties):
;; - Prevents visual formatting bleed between different major modes.
;; - Unlike the common workaround of stripping all text properties entirely
;;   (setq yank-excluded-properties t), this method is surgical. It only
;;   removes visual properties, ensuring that functional text properties
;;   remain fully intact.
;;
;; This configuration intentionally disables the ability to copy and paste
;; rich-text formatting. If you specifically require the preservation of text
;; colors or weights across buffers (for example, when using enriched-mode or
;; composing HTML emails), you should omit this setting.
(push 'face yank-excluded-properties)

;;; Clipboard: Invisible text

;; Remove invisible characters from strings before sending them to the OS. Emacs
;; keeps the full string with text properties inside its own kill ring, while
;; external applications receive only the visible characters.
(defun my/strip-invisible-text (text)
  "Return TEXT with invisible characters removed.
TEXT is the string to filter."
  (with-temp-buffer
    (insert text)
    ;; Iterate backward from point-max to point-min so deleting a character does
    ;; not shift the buffer positions of remaining characters to inspect.
    (let ((pos-index (point-max)))
      (while (> pos-index (point-min))
        (setq pos-index (1- pos-index))
        (when (invisible-p pos-index)
          (delete-region pos-index (1+ pos-index)))))
    (buffer-string)))

;; Wrapper used when a clipboard package (such as xclip or clipetty in tmux) has
;; already set `interprogram-cut-function' to a custom handler.
(defun my/filter-clipboard-invisible (orig-fn text &rest args)
  "Pass only visible characters of TEXT to ORIG-FN.
ORIG-FN is the clipboard function being advised.
ARGS are extra arguments forwarded to ORIG-FN."
  (apply orig-fn (my/strip-invisible-text text) args))

;; Advise the existing `interprogram-cut-function' if one is active (common in
;; terminal/tmux setups), or fall back to wrapping `gui-select-text' for GUI
;; sessions where `interprogram-cut-function' may not yet be populated.
(if interprogram-cut-function
    (advice-add interprogram-cut-function :around
                #'my/filter-clipboard-invisible)
  (setq interprogram-cut-function
        (lambda (text &optional push)
          (gui-select-text (my/strip-invisible-text text) push))))

;; ;; Per mode
;; ;; Copy-paste without org-mode or markdown-mode formatting bleeding into other
;; ;; buffers. Alternative to: (push 'face yank-excluded-properties)
;; ;; URL: https://www.jamescherti.com/emacs-fix-org-mode-copy-paste-yank-bleed/
;; (defun my-strip-face-properties-from-string (string)
;;   "Remove visual face properties from STRING."
;;   (remove-text-properties 0 (length string)
;;                           '(face nil font-lock-face nil)
;;                           string)
;;   string)
;;
;; (defun my-enable-plain-text-copy ()
;;   "Strip visual face properties from copied text in the current buffer."
;;   (add-function :filter-return
;;                 (local 'filter-buffer-substring-function)
;;                 #'my-strip-face-properties-from-string))
;;
;; (add-hook 'markdown-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'markdown-ts-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'org-mode-hook #'my-enable-plain-text-copy)
;;
;; ;; Other modes
;; (add-hook 'prog-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'text-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'conf-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'diff-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'help-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'info-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'compilation-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'shell-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'eshell-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'magit-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'dired-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'term-mode-hook #'my-enable-plain-text-copy)
;; (add-hook 'vterm-mode-hook #'my-enable-plain-text-copy)

;;; Useful functions

;;; Ignored errors

;; Org + vertico preview error: Debugger entered--Lisp error: (error "rx '**'
;; range error")

;;; Mac

(setq ;; Control ^ = Control
 ;; Command = Fn/Globe
 ;; Fn/Globe = Command
 mac-command-modifier 'control
 mac-option-modifier 'meta)

;;; ibuffer

(setq
 ibuffer-modified-char ?\s

 ;;; ibuffer

 ;; The number of hours before a buffer is considered "old".
 ibuffer-old-time 2

 ;; If non-nil, don't ask for confirmation of "dangerous" operations.
 ibuffer-expert t

 ;; If non-nil, summarize Ibuffer columns.
 ibuffer-display-summary nil

 ;; If non-nil, display Ibuffer in another window by default.
 ;; ibuffer-use-other-window nil

 ibuffer-use-header-line nil

 ;; ibuffer-default-shrink-to-minimum-size t

 ;; Prevent long file names from wrapping when using olivetti
 ibuffer-truncate-lines t

 ibuffer-default-display-maybe-show-predicates nil

 ;; ibuffer-formats
 ;; '((mark modified read-only " "
 ;;         (name 55 55 :left :nil) " "
 ;;         (size-h 9 -1 :right) " "
 ;;         (mode 16 16 :left :elide) " "
 ;;         filename-and-process))
 )

(add-hook 'ibuffer-hook
          (lambda ()
            ;; For some reason, ibuffer-truncate-lines doesn't work (TODO)
            (wizard-hide-truncation-and-continuation-indicators)
            ;; (toggle-truncate-lines 1)
            ))

(add-hook 'ibuffer-mode-hook
          (lambda ()
            (require 'ibuf-ext)
            (when (fboundp 'ibuffer-switch-to-saved-filter-groups)
              (ibuffer-switch-to-saved-filter-groups "default"))))

(defun my-ibuffer-apply-default-groups ()
  "Apply the saved default filter groups to the current Ibuffer."
  (ibuffer-switch-to-saved-filter-groups "default"))
(add-hook 'ibuffer-mode-hook #'my-ibuffer-apply-default-groups)

(with-eval-after-load 'ibuffer
  ;; Close the [ Default ] fold
  (defun my-ibuffer-collapse-default (name)
    "Collapse the Default group after loading the saved layout NAME."
    (when (equal name "default")
      (add-to-list 'ibuffer-hidden-filter-groups "Default")
      (ibuffer-update nil t)))
  (with-eval-after-load 'ibuf-ext
    (advice-remove 'ibuffer-switch-to-saved-filter-groups
                   #'my-ibuffer-collapse-other)
    (advice-add 'ibuffer-switch-to-saved-filter-groups :after
                #'my-ibuffer-collapse-default))

  ;; Add size
  (define-ibuffer-column size-h
    (:name "Size" :inline t)
    (cond
     ((> (buffer-size) 1000000) (format "%7.1fM" (/ (buffer-size) 1000000.0)))
     ((> (buffer-size) 1000) (format "%7.1fk" (/ (buffer-size) 1000.0)))
     (t (format "%8d" (buffer-size))))))

;;; saveplace

(setq
 ;; Optimize I/O by skipping filesystem readability checks
 ;; TODO: minimal-emacs?
 ;;
 ;; When set to nil (the optimization): Emacs skips the file-readable-p checks
 ;; completely. It takes the list from RAM and writes it straight to disk in one
 ;; operation, completely bypassing the file existence overhead.
 ;; save-place-forget-unreadable-files nil

 ;; Keep the alist bounded to prevent parsing slowdowns
 save-place-limit 500)

;;; Display line numbers

;; (defun my-setup-display-line-numbers-mode ()
;;   "Setup `display-line-numbers-mode'."
;;   (cond
;;    ((derived-mode-p 'markdown-mode
;;                     'markdown-ts-mode
;;                     'org-mode)
;;     ;; (setq-local display-line-numbers-type 'relative)
;;     (display-line-numbers-mode 1))
;;
;;    (t
;;     ;; (setq-local display-line-numbers-type 'visual)
;;     (display-line-numbers-mode 1))))
;; (add-hook-text-editing-modes 'my-setup-display-line-numbers-mode)

;; (add-hook 'my-scratch-buffer-created-hook 'my-setup-display-line-numbers-mode)
(add-hook 'my-scratch-buffer-created-hook 'display-line-numbers-mode)

;; display-line-numbers-type: Set this to t (absolute line numbers). Absolute
;; line numbers are significantly faster to render than 'relative or 'visual.
;; The 'relative and 'visual settings force the Emacs C-level redisplay engine
;; to recalculate numbers dynamically based on the current cursor position and
;; visual line wrapping, which increases CPU load during vertical movement.
;; Use absolute numbers; 'relative and 'visual are significantly slower
;;
;; t=absolute
;; (setq-default display-line-numbers-type t) ; fast
;; (setq-default display-line-numbers-type 'visual) ; visual is slow
;; (setq-default display-line-numbers-type 'relative)

(setq
 ;; t is slow. Use nil.
 ;; Scroll profiling: 7% + display-line-numbers-update-width
 ;;
 ;; display-line-numbers-grow-only: Ensure this remains nil (which is the
 ;; default). If you set this to t, the minor mode adds the
 ;; display-line-numbers-update-width function to the pre-command-hook. This
 ;; forces Emacs to execute an extra Lisp function before every single
 ;; keystroke, adding unnecessary overhead to the command loop.
 ;; display-line-numbers-grow-only nil

 ;; Setting display-line-numbers-current-absolute to nil can provide a
 ;; micro-optimization, but only if you are already using relative line numbers.
 ;;
 ;; - What it does: When you use relative (or visual) line numbers, setting
 ;;   display-line-numbers-current-absolute to t (the default) tells Emacs to
 ;;   display the actual absolute line number on your current cursor line,
 ;;   instead of a 0.
 ;; - The performance impact: Setting it to nil saves the C-level redisplay
 ;;   engine from having to run a conditional branch to check "is this the current
 ;;   line?" and format it differently while rendering the margin.
 ;; - This optimization is extremely minor. Because this variable only applies
 ;;   when display-line-numbers-type is set to relative or visual, you are still
 ;;   incurring the much larger performance penalty of recalculating relative
 ;;   offsets for every other visible line on the screen.
 ;;
 ;; If raw vertical movement speed is your ultimate goal, setting
 ;; display-line-numbers-type to t (absolute) remains significantly faster than
 ;; using relative with display-line-numbers-current-absolute set to nil.
 display-line-numbers-current-absolute nil)  ;; t=line num / nil=0

;;; apheleia

(with-eval-after-load 'apheleia
  (setq apheleia-mode-alist nil)
  (setq apheleia-formatters nil)

  ;; Elisp
  (progn
    (setf (alist-get 'lisp-indent apheleia-formatters)
          'apheleia-indent-lisp-buffer)
    (setf (alist-get 'emacs-lisp-mode apheleia-mode-alist) 'lisp-indent))

  ;; Python
  (progn
    ;; (setf (alist-get 'isort apheleia-formatters) '("isort" "--stdout" "-"))

    ;; Create one super-formatter that sorts imports (I) and fixes PEP 8 (E, W)
    ;; (setf (alist-get 'ruff-isort apheleia-formatters)
    ;;       '("ruff" "check"
    ;;         "-n"
    ;;         "--select" "I,E,W"   ;; I = isort, E/W = pycodestyle (autopep8)
    ;;         "--fix" "--fix-only"
    ;;         "--stdin-filename" filepath
    ;;         "-"))

    ;; Ruff: Format code (replaces autopep8/Black)
    (setf (alist-get 'ruff-format apheleia-formatters)
          '("ruff" "format"
            ;; "--line-length=88"         ;; Set your strict line length
            ;; "--target-version=py311"   ;; Example: Tell Ruff your Python version
            ;; "--skip-magic-trailing-comma" ;; Example: Another formatting tweak
            "--silent"                 ;; Keep Apheleia quiet
            "-"))

    ;; (setf (alist-get 'autopep8 apheleia-formatters)
    ;;       '("autopep8"
    ;;         "--max-line-length=88"
    ;;         ;; --aggressive is too aggressive when it comes to max-line-length
    ;;         ;; "--aggressive"
    ;;         ;; "--aggressive"
    ;;         "-"))
    )

  (cond
   ((executable-find "ruff")
    ;; Ruff

    ;; (setf (alist-get 'ruff-isort apheleia-formatters)
    ;;       '("ruff" "check" "-n" "--select" "I" "--fix" "--fix-only"
    ;;         "--stdin-filename" filepath "-"))

    ;; (setf (alist-get 'python-mode apheleia-mode-alist) '(autopep8 ruff-isort))
    ;; (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(autopep8 ruff-isort))

    (setf (alist-get 'python-mode apheleia-mode-alist) '(ruff-format
                                                         ;; ruff-isort
                                                         ))
    (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(ruff-format
                                                            ;; ruff-isort
                                                            )))

   ;; (t
   ;;  ;; Legacy
   ;;  (setf (alist-get 'autopep8 apheleia-formatters)
   ;;        '("autopep8"
   ;;          "--max-line-length=88"
   ;;          ;; --aggressive is too aggressive when it comes to max-line-length
   ;;          ;; "--aggressive"
   ;;          ;; "--aggressive"
   ;;          "-"))
   ;;
   ;;  (setf (alist-get 'python-mode apheleia-mode-alist) '(isort autopep8))
   ;;  (setf (alist-get 'python-ts-mode apheleia-mode-alist) '(isort autopep8)))
   )



  ;; SH/Bash shell scripts
  (setf (alist-get 'shfmt apheleia-formatters)
        '("shfmt" "--binary-next-line"
          "-filename" filepath
          (when (and apheleia-formatters-respect-indent-level
                     (boundp 'sh-basic-offset))
            (list "-i" (number-to-string sh-basic-offset)))
          "-"))

  (setf (alist-get 'sh-mode apheleia-mode-alist) '(shfmt))
  (setf (alist-get 'bash-ts-mode apheleia-mode-alist) '(shfmt))

  (defun my-apheleia-sh-mode-setup ()
    "Enable shfmt in `sh-mode' only if the shell is Bash."
    ;; To prevent it, for example, from replacing `cmd` with $(cmd)
    (if (eq sh-shell 'bash)
        (setq-local apheleia-formatter '(shfmt))
      (setq-local apheleia-formatter nil)))

  (add-hook 'bash-ts-mode-hook 'my-apheleia-sh-mode-setup)
  (add-hook 'sh-mode-hook 'my-apheleia-sh-mode-setup))

;;; apheleia php (sh)

;; (with-eval-after-load 'apheleia
;;   (setf (alist-get 'phpcbf apheleia-formatters)
;;         '("sh" "-c"
;;           "\"$@\" >&2; status=$?; case \"$status\" in 0|1|2) exit 0 ;; *) exit \"$status\" ;; esac"
;;           "apheleia-phpcbf"
;;           "phpcbf"
;;           (concat "--standard="
;;                   (expand-file-name "~/.config/phpcs/pear.xml"))
;;           inplace)
;;         (alist-get 'php-mode apheleia-mode-alist) 'phpcbf
;;         (alist-get 'php-ts-mode apheleia-mode-alist) 'phpcbf))

;;; TODO: DELETE: apheleia php (elisp, but a little more complicated)

;; (require 'cl-lib)
;;
;; (defun my-apheleia-phpcbf-cleanup (file)
;;   "Delete temporary FILE after PHPCBF finishes."
;;   (ignore-errors
;;     (delete-file file)))
;;
;; (defun my-apheleia-phpcbf-finish (scratch callback file err stdout)
;;   "Copy formatted FILE into SCRATCH and invoke CALLBACK.
;; ERR contains a process error, or nil.  STDOUT is the process output
;; buffer supplied by Apheleia."
;;   (unless err
;;     (setq err
;;           (condition-case error-data
;;               (progn
;;                 (unless (buffer-live-p scratch)
;;                   (error "PHPCBF scratch buffer is no longer available"))
;;                 (with-current-buffer stdout
;;                   (erase-buffer)
;;                   (insert-file-contents-literally file))
;;                 (with-current-buffer scratch
;;                   (erase-buffer)
;;                   (insert-buffer-substring stdout))
;;                 nil)
;;             (error error-data))))
;;   (funcall callback err))
;;
;; (cl-defun my-apheleia-phpcbf-buffer
;;     (&key buffer scratch callback formatter remote &allow-other-keys)
;;   "Format SCRATCH asynchronously with PHPCBF and invoke CALLBACK.
;; BUFFER supplies the original buffer context.  FORMATTER identifies
;; the Apheleia formatter.  REMOTE supplies the remote connection prefix.
;; Accept exit codes 0, 1, and 2, including partial fixes under PHPCBF 3."
;;   (require 'apheleia-formatters)
;;   (when (and (fboundp 'apheleia--formatter-context)
;;              (fboundp 'apheleia-formatter--output-fname)
;;              (fboundp 'apheleia--execute-formatter-process))
;;     (with-current-buffer buffer
;;       (let* ((context
;;               (apheleia--formatter-context
;;                (or formatter 'phpcbf)
;;                '("phpcbf"
;;                  (concat "--standard="
;;                          (expand-file-name "~/.config/phpcs/pear.xml"))
;;                  inplace)
;;                remote
;;                scratch))
;;              (file (apheleia-formatter--output-fname context)))
;;         (condition-case error-data
;;             (apheleia--execute-formatter-process
;;              :ctx context
;;              :exit-status
;;              (lambda (status)
;;                (memq status '(0 1 2)))
;;              :callback
;;              (apply-partially
;;               #'my-apheleia-phpcbf-finish scratch callback file)
;;              :ensure
;;              (apply-partially #'my-apheleia-phpcbf-cleanup file))
;;           (error
;;            (my-apheleia-phpcbf-cleanup file)
;;            (signal (car error-data) (cdr error-data))))))))
;;
;; (with-eval-after-load 'apheleia
;;   (setf (alist-get 'phpcbf apheleia-formatters)
;;         #'my-apheleia-phpcbf-buffer
;;         (alist-get 'php-mode apheleia-mode-alist) 'phpcbf
;;         (alist-get 'php-ts-mode apheleia-mode-alist) 'phpcbf))

;;; Apheleia php simplified (Elisp, no reliance on sh)

;; ============================================================================
;; Rationale: Why PHPCBF Requires a Custom Apheleia Formatter Function
;; ============================================================================
;;
;; Non-Standard Exit Codes in PHPCBF
;; ---------------------------------
;; Standard command-list formatters in `apheleia-formatters' are executed via
;; `apheleia--run-formatter-process', which hardcodes the success check to
;; `zerop' (only exit status 0 is treated as success).
;;
;; However, `phpcbf' (PHP Code Beautifier and Fixer) uses bitmask-like exit
;; codes to report whether changes were made, and these codes vary across
;; PHP_CodeSniffer versions:
;;
;;   - Exit 0: No fixable errors were found; the file was left untouched.
;;   - Exit 1: All fixable errors were successfully fixed.
;;   - Exit 2: Some fixable errors were fixed, but others could not be fixed
;;             automatically (partial fix), or unfixable warnings remain.
;;   - Exit 3+: A fatal processing, configuration, or syntax error occurred.
;;
;; Because `phpcbf' returns 1 or 2 whenever it actually formats code, a standard
;; Apheleia command list treats every successful format as a failure and
;; discards the changes. By calling `apheleia--execute-formatter-process'
;; directly, we can pass a custom `:exit-status' predicate that accepts 0, 1,
;; and 2 as valid outcomes.
;;
;; In-Place Temporary Files vs. Standard Input/Output
;; --------------------------------------------------
;; Although `phpcbf' supports reading from stdin (`-'), passing PHP code over
;; stdio is fragile in practice:
;;
;;   - If `display_errors' or `error_reporting' is enabled in the user's
;;     `php.ini', PHP CLI deprecation notices or warnings are printed directly
;;     to stdout alongside the formatted source code, corrupting the buffer.
;;   - Certain PHP_CodeSniffer versions and third-party sniffs emit summary
;;     headers or diagnostic messages to stdout even when `-q' (quiet) is set.
;;
;; Using the `inplace' symbol inside `apheleia--formatter-context' instructs
;; Apheleia to write the `scratch' buffer to an isolated temporary file.
;; `phpcbf' modifies that temporary file on disk, and
;; `my-apheleia-phpcbf-finish' reads the clean file contents back into
;; `scratch', completely ignoring any noise written to stdout.
;;
;; Pure Elisp vs. Shell Wrappers (`apheleia-phpcs' / `sh -c')
;; ----------------------------------------------------------
;; Apheleia ships with a `scripts/formatters/apheleia-phpcs' shell script to
;; work around `phpcbf' exit codes. Avoiding that wrapper (and `sh -c' hacks) in
;; favor of pure Elisp provides several advantages:
;;
;;   - No dependency on a POSIX shell (`/bin/sh'), avoiding subshell startup
;;     overhead and path/quoting issues across platforms.
;;   - Explicit control over which `--standard' ruleset is passed and which exit
;;     codes (0, 1, and 2) are accepted.
;;
;; Preserving Apheleia's Internal Lifecycle
;; ----------------------------------------
;; Rather than spawning a raw process with `make-process', this implementation
;; delegates context creation and execution to `apheleia--formatter-context' and
;; `apheleia--execute-formatter-process'. This preserves Apheleia's built-in
;; machinery for:
;;
;;   - Interrupting and killing overlapping formatter processes on rapid saves.
;;   - Capturing stderr into `*apheleia-phpcbf-log*' when formatting fails.
;;   - Running `apheleia-formatter-exited-hook'.
;;   - Handling remote buffers over TRAMP according to
;;     `apheleia-remote-algorithm'.
;;   - Guaranteeing temporary file cleanup via the `:ensure' callback and
;;     `condition-case' error handling.
;; ============================================================================

(defun my-apheleia-phpcbf-cleanup (file)
  "Delete temporary FILE after PHPCBF finishes.
FILE is the path to the temporary file created for in-place formatting,
or nil if no file was created."
  (when file
    (ignore-errors
      (delete-file file))))

(defun my-apheleia-phpcbf-finish (scratch callback file err _stdout)
  "Copy formatted FILE into SCRATCH and invoke CALLBACK.
SCRATCH is the temporary buffer holding the formatted result.
CALLBACK is the function invoked when formatting finishes.
FILE is the path to the temporary file modified in place by PHPCBF.
ERR is the error value from the formatter process, or nil on success.
_STDOUT is the process standard output buffer supplied by Apheleia."
  (unless err
    (setq err
          (condition-case error-data
              (progn
                (unless (buffer-live-p scratch)
                  (error "PHPCBF scratch buffer is no longer available"))
                (with-current-buffer scratch
                  (erase-buffer)
                  (insert-file-contents-literally file))
                nil)
            (error error-data))))
  (funcall callback err))

(defun my-apheleia-phpcbf-buffer (&rest args)
  "Format a buffer asynchronously with PHPCBF using keyword ARGS.
ARGS is a plist supplied by `apheleia--run-formatter-function' containing:
- `:buffer': The original buffer being formatted.
- `:scratch': The temporary buffer to populate with formatted output.
- `:callback': The function to invoke with an error symbol/data or nil.
- `:formatter': The symbol identifying the active Apheleia formatter.
- `:remote': The remote file-handler prefix for TRAMP buffers, or nil."
  (require 'apheleia-formatters)
  (let ((buffer (plist-get args :buffer))
        (scratch (plist-get args :scratch))
        (callback (plist-get args :callback))
        (formatter (plist-get args :formatter))
        (remote (plist-get args :remote)))
    (if (and (fboundp 'apheleia--formatter-context)
             (fboundp 'apheleia-formatter--output-fname)
             (fboundp 'apheleia--execute-formatter-process))
        (with-current-buffer buffer
          (if (not (executable-find "phpcbf" (eq apheleia-remote-algorithm 'remote)))
              (funcall callback (cons 'error "Could not find executable for phpcbf"))
            (let (context file)
              (condition-case error-data
                  (setq context (apheleia--formatter-context
                                 (or formatter 'phpcbf)
                                 '("phpcbf"
                                   (concat "--standard="
                                           (expand-file-name "~/.config/phpcs/pear.xml"))
                                   inplace)
                                 remote
                                 scratch)
                        file (apheleia-formatter--output-fname context))
                (error
                 (setq context nil)
                 (my-apheleia-phpcbf-cleanup file)
                 (funcall callback error-data)))
              (when context
                (apheleia--execute-formatter-process
                 :ctx context
                 :exit-status (lambda (status) (memq status '(0 1 2)))
                 :callback (apply-partially
                            #'my-apheleia-phpcbf-finish scratch callback file)
                 :ensure (apply-partially #'my-apheleia-phpcbf-cleanup file))))))
      (funcall callback (cons 'error "Apheleia internal APIs are unavailable")))))

(with-eval-after-load 'apheleia
  (setf (alist-get 'phpcbf apheleia-formatters) #'my-apheleia-phpcbf-buffer
        (alist-get 'php-mode apheleia-mode-alist) 'phpcbf
        (alist-get 'php-ts-mode apheleia-mode-alist) 'phpcbf))

;;; Elisp

;; (defun better-jump--setup-imenu-elisp ()
;;   "Setup imenu."
;;   (setq-local imenu-generic-expression
;;               (cl-remove-if (lambda (item)
;;                               (or (string= (car item) "Packages")
;;                                   (string= (car item) "Variables")
;;                                   (string= (car item) "Types")))
;;                             imenu-generic-expression)))

(defun better-jump--setup-imenu-elisp ()
  "Setup imenu."
  (setq-local imenu-generic-expression
              (seq-remove (lambda (item)
                            (member (car item) '("Packages"
                                                 "Variables"
                                                 "Types")))
                          imenu-generic-expression)))

(add-hook 'emacs-lisp-mode-hook #'better-jump--setup-imenu-elisp)

;; elisp evil-imenu

;; (let ((sym-regexp (or (bound-and-true-p lisp-mode-symbol-regexp)
;;                       "\\(?:\\sw\\|\\s_\\|\\\\.\\)+")))
;;   (add-to-list
;;    'lisp-imenu-generic-expression
;;    (list "Packages"
;;          (concat "^\\s-*("
;;                  (eval-when-compile
;;                    (regexp-opt '("use-package" "require") t))
;;                  "\\s-+\\(" sym-regexp "\\)")
;;          2))
;;   (add-to-list
;;    'lisp-imenu-generic-expression
;;    (list "Hydras"
;;          (concat "^\\s-*("
;;                  (eval-when-compile
;;                    (regexp-opt '("defhydra") t))
;;                  "\\s-+\\(" sym-regexp "\\)")
;;          2)))

(with-eval-after-load 'lisp-mode
  (add-to-list 'lisp-imenu-generic-expression
               `("Evil Definitions"
                 ,(rx line-start
                      (* space)
                      "("
                      (or
                       ;; Functions
                       "evil-define-command"
                       "evil-define-motion"
                       "evil-define-operator"
                       "evil-define-state"
                       "evil-define-text-object"
                       ;; Other
                       ;; "evil-define-avy-motion"
                       ;; "evil-define-interactive-code"
                       ;; "evil-define-key"
                       ;; "evil-define-key*"
                       ;; "evil-define-keymap"
                       ;; "evil-define-minor-mode-key"
                       ;; "evil-define-local-var"
                       ;; "evil-define-type"
                       ;; "evil-define-visual-selection"
                       )
                      (+ space)
                      (* (any "'" "#"))
                      (* "(")
                      (group
                       (+ (or word (syntax symbol)))))
                 1)
               t))

;;; Last resort hjkl

(defun my-forward-char-same-line ()
  "Forward char can go paste the ellipsis.
This function prevents forward char from going to another line, which is
generally one of the lines that are folded."
  (interactive)
  (ignore-errors
    (if (or (derived-mode-p 'fundamental-mode)
            (region-active-p))
        (right-char)
      (when (= (line-number-at-pos)
               (save-excursion (right-char)
                               (line-number-at-pos)))
        (right-char)))))

(defun my-backward-char-same-line ()
  "Backward to the same line."
  (interactive)
  (ignore-errors
    (if (or (derived-mode-p 'fundamental-mode)
            (region-active-p))
        (left-char)
      (if (= (current-column) 0)
          ;; Prevent the cursor from changing the line
          (when (= (line-number-at-pos)
                   (save-excursion (left-char)
                                   (line-number-at-pos)))
            (left-char))
        ;; We can go to the previous line because the cursor could be next to an
        ;; Ellipsis
        (left-char)))))

(with-eval-after-load 'eldoc
  (eldoc-add-command 'my-backward-char-same-line)
  (eldoc-add-command 'my-forward-char-same-line))

;; Last resort hjkl
(unless noninteractive
  (when (fboundp 'my-backward-char-same-line)
    (global-set-key (kbd "M-h") #'my-backward-char-same-line))
  (when (fboundp 'my-forward-char-same-line)
    (global-set-key (kbd "M-l") #'my-forward-char-same-line)))

;;; Persist text scale

;; Ensure `consult' preview buffers can successfully record their filenames
;; by allowing `persist-text-scale-restore' to run during the initial file load.
(with-eval-after-load 'consult
  (add-to-list 'consult-preview-allowed-hooks 'persist-text-scale-restore))

;; (defvar-local my-window-redisplay-last-text-scale-amount nil
;;   "Store the last text scale amount for window redisplay checks.")
;;
;; (defun my-window-redisplay ()
;;   "Redisplay window."
;;   (when (bound-and-true-p text-scale-mode-amount)
;;     (let ((amount text-scale-mode-amount))
;;       (when (or (null my-window-redisplay-last-text-scale-amount)
;;                 (/= amount my-window-redisplay-last-text-scale-amount))
;;         (setq my-window-redisplay-last-text-scale-amount amount)
;;         (let ((window (selected-window)))
;;           (if (<= emacs-major-version 27)
;;               (run-hook-with-args 'window-size-change-functions window)
;;             (run-hook-with-args 'window-state-change-functions window))))))
;;   (run-hooks 'window-configuration-change-hook))
;;
;; (defun my-persist-text-scale-adjust ()
;;   "Ensure the window is updated.
;; I have identified an issue that affects Emacs packages such as eat (terminal)
;; and visual-fill-column. Functions like `text-scale-increase`,
;; `text-scale-decrease`, and `text-scale-set` do not trigger hooks like
;; `window-configuration-change-hook`. As a result, the eat package does not
;; immediately update the window when the text scale is changed, and
;; visual-fill-column does not update the margin right away (it updates only after
;; the window is resized). This function fixes these issues."
;;   (when (or (derived-mode-p 'eat-mode)
;;             (bound-and-true-p visual-fill-column-mode))
;;     (my-window-redisplay)))
;;
;; ;; Force windows update
;; (add-hook 'text-scale-mode-hook #'my-persist-text-scale-adjust)

(defvar my-window-redisplay-last-text-scale-amount nil)

(defun my-persist-text-scale-function ()
  "Return the persist text scale category."
  ;; Corfu context menu adjusts the text size based on the size of the
  ;; window from which the text completion is triggered. It should be
  ;; ignored.
  (let ((buffer-name (buffer-name)))
    (cond
     ;; Temporary / Popup Buffers to Ignore
     ;; ((or
     ;;   (string= buffer-name " *transient*")
     ;;   (string= buffer-name " *which-key*")  ; TODO add to official package
     ;;   (string= buffer-name " *lv*")                  ; Hydra/LV popups
     ;;   (string= buffer-name "*Ediff Control Panel*")
     ;;   (string-match-p "\\` \\*posframe" buffer-name)   ; Posframe popups
     ;;   (string-match-p "\\` \\*company" buffer-name))   ; Company popups
     ;;  :ignore)

     ;;((string-prefix-p ))

     ;; TODO: add to the official one
     ((string-prefix-p "*Embark Export:" buffer-name)
      "c:embark-export")

     ;; ((string-prefix-p "*Org Src" buffer-name)
     ;;  "c:org-src")
     ;;
     ;; ((string-prefix-p "*magit" buffer-name)
     ;;  "c:magit")

     ;; ((string-prefix-p "*sdcv:" buffer-name)
     ;;  "c:sdcv")
     ;; ((string-prefix-p "*helpful" buffer-name)
     ;;  "c:helpful")

     )))

(with-eval-after-load 'persist-text-scale
  (setq persist-text-scale-buffer-category-function
        #'my-persist-text-scale-function))

;;; Display buffer alist

(unless noninteractive
  (setq display-buffer-alist
        (append '(("\\*pathaction:" (display-buffer-at-bottom) (window-height . 0.33))
                  ("\\*CPU-Profiler-Report" (display-buffer-at-bottom))
                  ("\\*Memory-Profiler-Report" (display-buffer-at-bottom))
                  ("\\*Calendar\\*" (display-buffer-at-bottom)))
                display-buffer-alist))

  ;; Force Org selection menus and capture buffers into a dedicated bottom side
  ;; window. This prevents Emacs from spawning new graphical frames, which
  ;; occurs when pop-up-windows is nil and Org internally requests a window
  ;; split. The regular expression explicitly traps all three stages of the
  ;; capture process:
  ;;
  ;; - *Org Select*: The initial template selection menu.
  ;; - *Capture* (and numbered variants): The temporary buffer Org uses to
  ;;   expand templates.
  ;; - CAPTURE-: The final indirect buffer where the note is edited.
  (add-to-list
   'display-buffer-alist
   '("\\`\\*\\(Org \\(Select\\|Note\\)\\|Agenda Commands\\)\\*\\'\\|\\`\\*Capture\\*\\(?:<[0-9]+>\\)?\\'\\|\\`CAPTURE-"
     ;; Use side window for placement
     (display-buffer-in-side-window)
     ;; Ensure window is dedicated to this buffer
     (dedicated . t)
     ;; Position the window at the bottom of the frame
     (side . bottom)
     ;; Set slot to 0 to be the primary window in this side
     (slot . 0)
     ;; Set the height to 33% of the total frame height
     (window-height . 0.20)
     ;; Force the window to preserve the defined height
     (preserve-size . (t . t))
     ;; Apply window parameters to hide the mode line
     (window-parameters . ((mode-line-format . none))))
   'append)

  (push `(,(rx (or "*Org Agenda*" "*Agenda Commands*"))
          display-buffer-in-side-window
          (side . right)
          (slot . 0)
          (window-parameters . ((no-delete-other-windows . t)))
          (window-width . 100)
          (dedicated . t))
        display-buffer-alist))

;;; DISABLED: sh-mode: Highlight sh-mode and bash-ts-mode $variables

;; (progn
;;   (defun sh-script-match-variables (limit)
;;     "Search forward for env vars up to LIMIT, skipping comments and quotes."
;;     (catch 'found
;;       ;; The regex now matches ${anything_except_newline_and_closing_brace}
;;       ;; or standard unbracketed variables like $var, $1, $#
;;       (while (re-search-forward "\\$\\({[^}\n]+}\\|[[:alpha:]_][[:alnum:]_]*\\|[-#?@!]\\|[[:digit:]]+\\)" limit t)
;;         (let ((state (syntax-ppss)))
;;           ;; (nth 4 state) is non-nil if we are inside a comment
;;           ;; (nth 3 state) is the string delimiter character (e.g., ?\')
;;           (unless (or (nth 4 state)
;;                       (eq (nth 3 state) ?\'))
;;             (throw 'found t))))
;;       nil))
;;
;;   ;; This one works, but it also highlights the variable that are in comments
;;   (defvar sh-script-extra-font-lock-keywords
;;     '((sh-script-match-variables
;;        (0 font-lock-variable-name-face prepend))))
;;
;;   (defun sh-script-extra-font-lock-activate ()
;;     "Activate additional font-locking for variables in double-quoted strings."
;;     (font-lock-add-keywords nil sh-script-extra-font-lock-keywords))
;;
;;   (add-hook 'sh-mode-hook #'sh-script-extra-font-lock-activate)
;;   (add-hook 'bash-ts-mode-hook #'sh-script-extra-font-lock-activate))

;; NOTE: DEPRECATED
;; Highlight $variables
;; This one works, but it also highlights the variable that are in comments
;; (defvar sh-script-extra-font-lock-keywords
;;   '(("\\$\\({#?\\)?\\([[:alpha:]_][[:alnum:]_]*\\|[-#?@!]\\|[[:digit:]]+\\)"
;;      (2 font-lock-variable-name-face prepend))))
;; (defun sh-script-extra-font-lock-activate ()
;;   "Activate additional font-locking for variables in double-quoted strings."
;;   (font-lock-add-keywords nil sh-script-extra-font-lock-keywords))
;; (add-hook 'sh-mode-hook #'sh-script-extra-font-lock-activate)
;; (add-hook 'bash-ts-mode-hook #'sh-script-extra-font-lock-activate)



;;; Better highlight sh-mode and bash-ts-mode variables
(defvar my-sh-builtin-keywords
  '("cat" "cd" "chmod" "chown" "cp" "curl" "date" "echo" "find" "git" "grep"
    "kill" "less" "ln" "ls" "make" "mkdir" "mv" "pgrep" "pkill" "pwd" "rm"
    "sleep" "sudo" "touch")
  "A list of common shell commands to be fontified especially in `sh-mode'.")

;; Custom functions required to replace Doom's autoloaded regex matchers
(defun my-sh--match-variables-in-quotes (limit)
  "Match shell variables inside double quotes up to LIMIT."
  (catch 'found
    (while (re-search-forward "\\(\\$\\)\\([a-zA-Z0-9_]+\\|{[^}]*}\\)" limit t)
      (when (eq (nth 3 (syntax-ppss)) ?\")
        (throw 'found t)))))

(defun my-sh--match-command-subst-in-quotes (limit)
  "Match command substitutions inside double quotes up to LIMIT."
  (catch 'found
    ;; Replaced slow non-greedy "\\(\\$(.*?)\\)" with a fast
    ;; character class [^)]+
    (while (re-search-forward "\\(\\$\\([^)]+\\)\\)" limit t)
      (when (eq (nth 3 (syntax-ppss)) ?\")
        (throw 'found t)))))

(with-eval-after-load 'sh-script
  ;; Replace (modulep! +lsp) with standard feature check
  ;; (when (featurep 'lsp-mode)
  ;;   (add-hook 'sh-mode-hook #'lsp append))

  ;; TODO minimal emacs?
  (setq sh-indent-after-continuation 'always)

  ;; (add-hook 'sh-mode-hook (lambda () (setq mode-name "Sh")))

  ;; recognize function names with dashes in them
  ;; (add-to-list 'sh-imenu-generic-expression
  ;;              '(sh (nil "^\\s-*function\\s-+\\([[:alpha:]_-][[:alnum:]_-]*\\)\\s-*\\(?:()\\)?" 1)
  ;;                  (nil "^\\s-*\\([[:alpha:]_-][[:alnum:]_-]*\\)\\s-*()" 1)))

  ;; `sh-set-shell' is verbose about setting up indentation
  (when (fboundp 'sh-set-shell)
    (advice-add #'sh-set-shell :around
                (lambda (orig-fn &rest args)
                  (let ((inhibit-message t))
                    (apply orig-fn args)))))

  ;; 1. Fontifies variables in double quotes
  ;; 2. Fontify command substitution in double quotes
  ;; 3. Fontify built-in/common commands (see `my-sh-builtin-keywords')
  (defun my-sh-init-extra-fontification-handler ()
    (font-lock-add-keywords
     nil `((my-sh--match-variables-in-quotes
            (1 'font-lock-constant-face prepend)
            (2 'font-lock-variable-name-face prepend))
           (my-sh--match-command-subst-in-quotes
            (1 'sh-quoted-exec prepend))
           (,(regexp-opt my-sh-builtin-keywords 'symbols)
            ;; Changed `append` to `keep` so it doesn't overwrite comments
            (0 'font-lock-type-face keep)))))

  (when (fboundp 'my-sh-init-extra-fontification-handler)
    ;; Removed bash-ts-mode-hook to prevent severe performance penalties
    (add-hook 'sh-mode-hook #'my-sh-init-extra-fontification-handler))

  ;; autoclose backticks Ensure this only runs if smartparens is installed and
  ;; loaded
  ;; (with-eval-after-load 'smartparens
  ;;   (sp-local-pair 'sh-mode "`" "`" :unless '(sp-point-before-word-p sp-point-before-same-p)))
  )
;;; ansible


;;; Disable arrow in the fringe

(defun my-minibuffer-mode-setup ()
  "Setup minibuffer mode."
  ;; Remove the arrow when the line is wrapped
  (wizard-hide-truncation-and-continuation-indicators)
  (setq-local truncate-lines t))

(when (fboundp 'my-minibuffer-mode-setup)
  (add-hook 'minibuffer-setup-hook #'my-minibuffer-mode-setup))

(add-hook-text-editing-modes #'wizard-hide-truncation-and-continuation-indicators)
(add-hook 'my-scratch-buffer-created-hook 'wizard-hide-truncation-and-continuation-indicators)
(with-eval-after-load 'consult
  (add-hook 'consult-preview-allowed-hooks #'wizard-hide-truncation-and-continuation-indicators))

;;; DISABLED: Disable `smerge' mode paredit

(defun my-disable-modes-on-smerge ()
  "Disable `paredit-mode' when a git conflict happens."
  (when (bound-and-true-p smerge-mode)
    (when (and (derived-mode-p 'emacs-lisp-mode)
               (bound-and-true-p paredit-mode)
               (fboundp 'paredit-mode))
      (message "The `paredit-mode' has been disabled")
      (paredit-mode -1))))

(add-hook 'smerge-mode-hook #'my-disable-modes-on-smerge)

;;; Prune native comp tmp files

(defun my-clean-native-comp-temp-files ()
  "Delete temporary native compilation files from the temporary directory.
This targets files matching `emacs-async-comp-*' and
`emacs-int-comp-*' (including trampoline files) ending in .el."
  (interactive)
  (let* ((target-dir temporary-file-directory)
         ;; Regex matches both emacs-async-comp- and emacs-int-comp-
         ;;
         ;; Async Compilation Files (emacs-async-comp-): These files are
         ;; generated during the standard asynchronous native compilation of
         ;; Emacs Lisp libraries.
         ;;
         ;; Internal/Trampoline Files (emacs-int-comp-): These
         ;; files-specifically those matching your example
         ;; emacs-int-comp-subr--trampoline-are generated to handle function
         ;; advice on C primitives. The emacs-int-comp- files are specific to
         ;; native compilation. They are not generated by other standard Emacs
         ;; processes. Origin: Emacs primitives (functions written in C, like
         ;; write-region or car) cannot be natively advised (modified) directly.
         ;; When you use advice-add on a C primitive, Emacs must generate a
         ;; "trampoline" function. This small bridge function calls the original
         ;; C code while allowing Lisp-level advice to intervene.
         (regexp "^emacs-\\(?:async\\|int\\)-comp-.*\\.el$")
         ;; (regexp "^emacs-async-comp-.*\\.el$")
         (files (directory-files target-dir t regexp)))
    (dolist (file files)
      ;; Check existence to avoid race conditions
      ;; Safety Check: Explicitly verify the filename starts with "emacs"
      ;; Uses file-name-nondirectory to ignore the path components.
      (if (string-prefix-p "emacs-" (file-name-nondirectory file))
          (progn
            (delete-file file)
            ;; (message "Deleted native-comp temp file: %s" file)
            )
        ;; (message "Safety check failed (skipping): %s" file)
        ))))

;; Run this function automatically when asynchronous native compilation finishes
(add-hook 'native-comp-async-all-done-hook #'my-clean-native-comp-temp-files)
;; (add-hook 'kill-emacs-hook #'my-clean-native-comp-temp-files)

;;; vc

(defun my-log-view-diff-stay (orig-fun &rest args)
  "Advice to keep focus in the log buffer when showing diffs.
ORIG-FUN - the original function being advised
ARGS - the arguments passed to the original function"
  (save-selected-window
    (apply orig-fun args)))

(with-eval-after-load 'log-view
  (advice-add 'log-view-diff :around #'my-log-view-diff-stay))

;;; hideshow

(setq
 ;; hs-display-lines-hidden t
 hs-allow-nesting t
 hs-hide-comments-when-hiding-all t)

;; (setq hs-show-indicators t
;;       hs-indicator-type 'fringe)

;; (with-eval-after-load 'hideshow
;;   ;; TODO lightemacs?
;;   ;; Fringe
;;   (define-fringe-bitmap 'hs-marker [0 24 24 126 126 24 24 0])
;;   (defcustom hs-fringe-face 'hs-fringe-face
;;     "*Specify face used to highlight the fringe on hidden regions."
;;     :type 'face
;;     :group 'hideshow)
;;   (defface hs-fringe-face
;;     '((t (:foreground "#888" :box (:line-width 2 :color "grey75"
;;                                                :style released-button))))
;;     "Face used to highlight the fringe on folded regions"
;;     :group 'hideshow)
;;   (defcustom hs-face 'hs-face
;;     "*Specify the face to to use for the hidden region indicator"
;;     :type 'face
;;     :group 'hideshow)
;;   (defface hs-face
;;     '((t (:foreground "grey" :background unspecified :box nil)))
;;     "Face to hightlight the ... area of hidden regions"
;;     :group 'hideshow)
;;
;;   (defun display-code-line-counts (ov)
;;     (when (eq 'code (overlay-get ov 'hs))
;;       (let* (;;(marker-string "*fringe-dummy*")
;;              ;; (marker-length (length marker-string))
;;              (display-string (format "(%d)..."
;;                                      (count-lines (overlay-start ov)
;;                                                   (overlay-end ov)))))
;;         (overlay-put ov 'help-echo "Hiddent text. C-c,= to show")
;;         ;; (put-text-property 0 marker-length 'display
;;         ;;                    (list 'left-fringe 'hs-marker 'hs-fringe-face)
;;         ;;                    marker-string)
;;         ;; (overlay-put ov 'before-string marker-string)
;;         (put-text-property 0 (length display-string) 'face 'hs-face
;;                            display-string)
;;         (overlay-put ov 'display display-string))))
;;   (setq hs-set-up-overlay 'display-code-line-counts))

;;; server

;;; Golden-ratio

;; package cl is deprecated
;; NOTE: For some reason, this is always reinstalled.
;; (use-package golden-ratio
;;   :commands (golden-ratio
;;              golden-ratio-mode
;;              golden-ratio-toggle-widescreen
;;              golden-ratio-adjust)
;;   ;; :hook
;;   ;; (add-hook 'lightemacs-after-init-hook #'golden-ratio-mode)
;;   )

;;; Focus

;; (use-package focus
;;   :commands (focus-mode
;;              focus-change-thing
;;              focus-pin
;;              focus-unpin
;;              focus-next-thing
;;              focus-prev-thing
;;              focus-read-only-mode
;;              focus-turn-off-read-only-mode))

;;; Disabled packages

;; (use-package ws-butler
;;   :commands ws-butler-mode
;;   :init
;;   (defun my-setup-ws-butler ()
;;     "Setup `lsp-mode'."
;;     (when (and (fboundp 'ws-butler-mode)
;;                (not (my-code-checker-allowed-p)))
;;       (ws-butler-mode)))
;;   (add-hook 'find-file-hook #'my-setup-ws-butler))

;; (use-package quickrun
;;   :commands (quickrun
;;              quickrun-replace-region
;;              quickrun-eval-print
;;              quickrun-shell
;;              quickrun-with-arg
;;              quickrun-select
;;              quickrun-region
;;              quickrun-compile-only-select
;;              quickrun-compile-only))

;; ztree

;; (use-package ztree
;;   :commands ztree-diff)

;;; auto revert

;; (setq ;; revert-without-query (list ".")  ; Do not prompt
;;  auto-revert-stop-on-user-input nil)

;;; consult

;; (with-eval-after-load 'consult
;;   (setq consult-fd-args
;;         (concat (if lightemacs--fdfind-executable
;;                     lightemacs--fdfind-executable
;;                   "fd")
;;                 ;; This config
;;                 " --type f"
;;
;;                 ;; Lightemacs
;;                 " --hidden --exclude .git --absolute-path"
;;                 (if (memq system-type '(cygwin windows-nt ms-dos))
;;                     " --path-separator=/"
;;                   "")
;;
;;                 ;; Default
;;                 " --full-path --color=never")))

(with-eval-after-load 'consult
  (setq consult-buffer-filter
        (append '("^\*helpful"
                  "^\*sdcv"
                  "^\*EGLOT"
                  "^\*Help"
                  "^\*scratch\*"
                  "^\*tmux\*"
                  "^\*Warnings\*"
                  "^todo.org$"
                  "^\*Native-compile-Log\*"
                  "^\*Async-native-compile-log\*"
                  "^tmp-"
                  "^\*Ediff"
                  "^\*Compile-Log\*"
                  "^\*ansible-doc"
                  ;; "^\\*forge\\(?:-[a-z]+\\)"
                  "\\`magit\\(?:-[a-z]+\\)?:")
                consult-buffer-filter)))


;; TODO lightemacs?
;; Disable the column limit for consult search commands to prevent
;; the truncation of long file paths and text in the embark-collect buffer.

;; consult-preview-excluded-files: This variable already excludes remote (Tramp)
;; and .gpg files by default. You can expand this list of regular expressions to
;; exclude .min.js, .lock, or .sqlite files, preventing Emacs from choking if
;; you accidentally preview a heavy, unreadable file.
(setq consult-preview-excluded-files '("\\`/[^/|:]+:"
                                       "\\.asc\\'"
                                       "\\.gpg\\'"))

;;This truncates long lines in grep output. Keeping this relatively low prevents
;;Emacs from hanging when a search hits minified JavaScript or large JSON files.
;;Ensure you do not set this to nil.
(setq consult-grep-max-columns nil)

;; TODO consult-fontify-preserve: (Default: t). When enabled, consult-line
;; preserves syntax highlighting in the completion UI. Setting it to nil avoids
;; the jit-lock text property copying overhead, significantly speeding up
;; consult-line on massive buffers.

;; TODO: consult-fontify-max-size: (Default: 1048576 bytes). This sets the
;; threshold for whole-buffer fontification during commands like
;; consult-keep-lines. Lowering this value prevents Emacs from attempting
;; expensive syntax highlighting on large files before filtering.

;; TODO: consult-preview-partial-size: (Default: 1048576 bytes). For commands
;; like consult-find or consult-fd, Consult will only load a partial chunk of
;; files larger than this threshold. Decreasing this value speeds up the preview
;; mechanism when rapidly navigating through file lists.

;; TODO: consult-preview-max-count: (Default: 10). This limits how many file
;; buffers Consult keeps open temporarily during a preview session. Lowering it
;; reduces memory consumption and background processing when scrolling quickly.
(setq consult-preview-max-count 5)

;; Why it is best: By default, Consult previews every candidate instantly
;; ('any). If you hold down C-n or scroll the mouse wheel rapidly, Emacs
;; attempts to open, read, and fontify every file or buffer you pass over. This
;; causes severe scrolling stutter. Adding a 100ms debounce tells Consult to
;; wait until you pause on a candidate for a fraction of a second before
;; triggering the preview I/O, keeping navigation buttery smooth.
(setq consult-preview-key '(:debounce 0.03 any))

(setq consult-buffer-sources
      '(;; Active workspace (visible by default)
        consult-source-buffer

        ;; Project context (hidden; summon with 'p', 'B', 'F', 'R')
        consult-source-project-buffer-hidden
        consult-source-project-recent-file-hidden
        consult-source-project-root-hidden

        ;; File system history (hidden; summon with 'f', 'm', '*')
        consult-source-recent-file
        consult-source-modified-buffer
        consult-source-bookmark

        ;; Buffers from other frames/tabs & internal buffers (summon with 'o',
        ;; SPC)
        consult-source-other-buffer
        consult-source-hidden-buffer))

;; Manual trigger
;; This prevents any background file reads, disk I/O, or syntax highlighting
;; from occurring while you type or navigate. Previews will only load when you
;; explicitly press M-p. This is ideal for massive monorepos where reading a
;; file from disk to preview a consult-ripgrep match carries a heavy penalty.
;; (setq consult-preview-key (kbd "M-p"))

;;The Nuclear Option (Absolute Speed)
;; Why it is best: This completely disables the preview framework globally.
;; Consult will act as a standard completion engine, returning candidates
;; instantly with zero background overhead.
;; (setq consult-preview-key nil)

;;; Emacs bug: `markdown-ts-mode'

;; ;; Bug 1
;; ;; With markup hidden, trailing spaces in an ATX heading are invisible,
;; ;; so pressing SPC at the end of the heading appears to do nothing.
;; ;; Show those spaces while editing so the cursor visibly advances.
;; (defun my-markdown-ts-show-heading-spaces (node &rest _args)
;;   "Show trailing spaces on heading NODE while editing.
;; Ignore the remaining fontification arguments in _ARGS."
;;   (when (and markdown-ts-hide-markup (not (bound-and-true-p view-mode)))
;;     (save-excursion
;;       (goto-char (treesit-node-start node))
;;       (end-of-line)
;;       (let ((line-end (point)))
;;         (skip-chars-backward " \t" (line-beginning-position))
;;         (remove-text-properties (point) line-end '(invisible nil))))))
;;
;; (with-eval-after-load 'markdown-ts-mode
;;   (advice-add 'markdown-ts--fontify-atx-heading :after
;;               #'my-markdown-ts-show-heading-spaces))
;;
;; ;; Bug 2
;; ;; The ATX heading formatter skips the last character of the node because
;; ;; it assumes the heading ends in a newline.  At the end of a buffer
;; ;; without a final newline, apply the heading face to the skipped character.
;; (defun my-markdown-ts-fontify-heading-end (node &rest _args)
;;   "Apply the heading face to the last character of an ATX heading NODE.
;; Ignore the additional fontification arguments in _ARGS."
;;   (let ((end (treesit-node-end node)))
;;     (when (and (> end (treesit-node-start node))
;;                (not (eq (char-before end) ?\n)))
;;       (let* ((marker (treesit-node-child node 0))
;;              (text (treesit-node-text marker t)))
;;         (when (string-match "#+" text)
;;           (let* ((level (- (match-end 0) (match-beginning 0)))
;;                  (face (intern (format "markdown-ts-heading-%d" level))))
;;             (font-lock-append-text-property (1- end) end 'face face)))))))
;;
;; (with-eval-after-load 'markdown-ts-mode
;;   (advice-add 'markdown-ts--fontify-atx-heading :after
;;               #'my-markdown-ts-fontify-heading-end))

;;; rg: --no-messages

(with-eval-after-load 'consult
  (unless (member "--no-messages" (split-string consult-ripgrep-args))
    (setq consult-ripgrep-args
          (concat consult-ripgrep-args " --no-messages"))))

;;; battery angel

(defvar battery-angel--manage-compile-angel nil)

(defun setup-battery-angel-on-ac ()
  "This is called on AC."
  (interactive)
  (setopt auto-revert-interval 3)

  ;; Smooth scrolling
  ;; TODO handle if it is managed
  ;; (when (bound-and-true-p pixel-scroll-precision-mode)
  ;;   (pixel-scroll-precision-mode -1))

  ;; Flymake
  (setq flymake-no-changes-timeout (when (> (num-processors) 3) 0.8))
  (setq flymake-start-on-flymake-mode (when (> (num-processors) 8) t))

  (when (and battery-angel--manage-compile-angel
             (fboundp 'compile-angel-on-load-mode)
             (not compile-angel-on-load-mode))
    (compile-angel-on-load-mode 1))

  (setq corfu-auto-delay 0.1)

  (setq show-paren-delay 0.125)

  (setq eglot-send-changes-idle-time 0.5)

  (setq consult--gc-threshold (* 256 1024 1024))
  (setq consult--process-chunk (* 4 1024 1024))

  (setq consult-async-min-input 2)

  ;; Fast Consult
  (setq consult-async-input-debounce 0.05
        consult-async-input-throttle 0.13
        consult-async-refresh-delay 0.05))

(defun setup-battery-angel-on-bat ()
  "This is called on BAT."
  (interactive)
  (setopt auto-revert-interval 10)

  ;; Smooth scrolling
  ;; TODO handle if it is managed
  ;; (when (bound-and-true-p pixel-scroll-precision-mode)
  ;;   (pixel-scroll-precision-mode -1))

  ;; Flymake
  (setq flymake-no-changes-timeout nil)
  (setq flymake-start-on-flymake-mode nil)

  (when (and battery-angel--manage-compile-angel
             (fboundp 'compile-angel-on-load-mode)
             compile-angel-on-load-mode)
    (setq battery-angel--manage-compile-angel t)
    (compile-angel-on-load-mode -1))

  (setq corfu-auto-delay 0.24)

  (setq show-paren-delay 0.1)

  (setq eglot-send-changes-idle-time 1)

  (setq consult--gc-threshold (* 128 1024 1024))
  (setq consult--process-chunk (* 2 1024 1024))

  (setq consult-async-min-input 3)

  (setq consult-async-input-debounce 0.2
        consult-async-input-throttle 0.5
        consult-async-refresh-delay 0.2))

(setup-battery-angel-on-ac)

;; (require 'battery-angel)
;; (setq battery-angel-verbose t)
;; (add-hook 'lightemacs-emacs-startup-hook #'battery-angel-mode 90)
;; (add-hook 'battery-angel-on-ac-hook #'setup-battery-angel-on-ac)
;; (add-hook 'battery-angel-on-bat-hook #'setup-battery-angel-on-bat)

;;; inhibit mouse

;; Apply the following settings if you also want scrolling with an ordinary
;; mouse to be almost as smooth as scrolling with a touchpad, on systems other
;; than X:
;; (setq pixel-scroll-precision-large-scroll-height 40.0)

(setq
 ;; Keep scrolling after the wheel stops (inertia). Only effective on
 ;; touchpads. Set to nil so the display stops exactly when the input
 ;; stops: no overshoot or drift, at the cost of the touchpad
 ;; "flick" feel.
 pixel-scroll-precision-use-momentum nil
 ;; Interpolate (animate) scrolls from a physical mouse wheel so
 ;; discrete clicks feel as smooth as a touchpad.
 ;; Tradeoff: each click is spread over time, so quick successive clicks
 ;; can coalesce and the scroll lags the input slightly.
 pixel-scroll-precision-interpolate-mice t
 ;; Scales the distance of an interpolated scroll (default 2.0). 0.6 keeps
 ;; each click's scroll short, finer control, less content skipped per
 ;; click, but needs more clicks to travel far.
 pixel-scroll-precision-interpolation-factor 0.6
 ;; mouse-wheel-scroll-amount '(1 ((shift) . 1))
 ;; mouse-wheel-progressive-speed nil
 ;;
 ;; Threshold (px) above which a scroll is animated instead of applied at
 ;; once. Nil: large scrolls (shift+wheel, fast flicks) land instantly,
 ;; snappy navigation, but big jumps are not smoothed.
 pixel-scroll-precision-large-scroll-height nil)

(add-hook 'inhibit-mouse-mode-hook
          #'(lambda()
              (unless (and
                       ;; Exclude macOS Carbon environments where pixel
                       ;; scrolling is natively supported and does not
                       ;; require explicit activation.
                       (eq window-system 'mac)
                       (bound-and-true-p mac-carbon-version-string))
                (when (fboundp 'pixel-scroll-precision-mode)
                  (if (bound-and-true-p inhibit-mouse-mode)
                      (pixel-scroll-precision-mode -1)
                    (pixel-scroll-precision-mode 1))))))

;; TODO update terminal article
;; In terminal buffers, pixel scrolling intercepts Page Up and Page Down,
;; preventing programs such as `less' from paging through Git output. Override
;; the mode's keymap locally so the terminal handles those keys while pixel
;; scrolling remains enabled in other buffers.
;;
;; `pixel-scroll-precision-mode' is global, so disabling it from a terminal hook
;; would affect every buffer. An empty buffer-local override lets wheel events
;; reach the terminal's own bindings.
(defun my-terminal-disable-pixel-scroll-bindings ()
  "Let the terminal buffer handle its own scroll events."
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'pixel-scroll-precision-mode (make-sparse-keymap))
                    (assq-delete-all
                     'pixel-scroll-precision-mode
                     (copy-sequence minor-mode-overriding-map-alist)))))

(dolist (hook '(term-mode-hook vterm-mode-hook eat-mode-hook))
  (add-hook hook #'my-terminal-disable-pixel-scroll-bindings))

;;; Rainbow

;; (use-package rainbow-mode
;;   :commands rainbow-mode
;;   :no-require t)

;;; easysession scratch

(require 'easysession-scratch)
(when (fboundp 'easysession-scratch-mode)
  (easysession-scratch-mode 1))

;; (require 'easysession-eshell)
;; (when (fboundp 'easysession-eshell-mode)
;;   (easysession-eshell-mode 1))

;;; git-timemachine

;; (use-package git-timemachine
;;   :commands git-timemachine
;;   :bind (:map vc-prefix-map
;;               ("t" . git-timemachine)))

;;; stillness-mode

;; (use-package stillness-mode
;;   :commands stillness-mode
;;   :hook (lightemacs-after-init . stillness-mode))

;;; popper

;; shell-pop-default-directory "~/src"
;; shell-pop-shell-type (cond
;;                        ((eq system-type 'gnu/linux)
;;                         '("vterm" "*vterm*" #'vterm))
;;                        (IS-WINDOWS '("eshell" "*eshell*" #'eshell))
;;                        (t '("terminal" "*terminal*"
;;                             (lambda () (term shell-pop-term-shell)))))

;; (use-package popper
;;   :commands (popper-mode
;;              popper-echo-mode
;;              popper-cycle
;;              popper-toggle
;;              popper-toggle-type
;;              popper-cycle-backwards
;;              popper-kill-latest-popup)
;;
;;   :init
;;   (popper-mode 1)
;;
;;   :bind (("C-;"   . popper-toggle)
;;          ("M-;"   . popper-cycle)  ;; conflict with comment-dwim
;;          ;; ("C-M-;" . popper-toggle-type)
;;          )
;;
;;   :init
;;   (setq popper-window-height 80)
;;   (setq popper-display-control t)
;;
;;   ;; :hook
;;   ;; ((after-init . popper-mode)
;;   ;;  ;; (after-init . popper-echo-mode)
;;   ;;  )
;;
;;   :config
;;
;;   (setopt popper-reference-buffers
;;           '("\\*Messages\\*$"
;;             ;; "Output\\*$" "\\*Pp Eval Output\\*$"
;;             ;; "^\\*eldoc.*\\*$"
;;             ;; "\\*Compile-Log\\*$"
;;             ;; "\\*Completions\\*$"
;;             ;; "\\*Warnings\\*$"
;;             ;; "\\*Async Shell Command\\*$"
;;             ;; "\\*Apropos\\*$"
;;             ;; "\\*Backtrace\\*$"
;;             ;; "\\*Calendar\\*$"
;;             ;; "\\*Fd\\*$" "\\*Find\\*$" "\\*Finder\\*$"
;;             ;; "\\*Kill Ring\\*$"
;;             ;; "\\*Embark \\(Collect\\|Live\\):.*\\*$"
;;
;;             ;; compilation-mode
;;             ;; bookmark-bmenu-mode
;;             ;; comint-mode
;;             ;; help-mode helpful-mode
;;             ;; tabulated-list-mode
;;             ;; Buffer-menu-mode
;;
;;             ;; flymake-diagnostics-buffer-mode
;;             ;; flycheck-error-list-mode flycheck-verify-mode
;;             ;;
;;             ;; gnus-article-mode devdocs-mode
;;             ;; grep-mode occur-mode rg-mode deadgrep-mode ag-mode pt-mode
;;             ;; youdao-dictionary-mode osx-dictionary-mode fanyi-mode
;;             ;; "^\\*gt-result\\*$" "^\\*gt-log\\*$"
;;             ;;
;;             ;; "^\\*Process List\\*$" process-menu-mode
;;             ;; list-environment-mode cargo-process-mode
;;             ;;
;;             ;; "^\\*.*eat.*\\*.*$"
;;             ;; "^\\*.*eshell.*\\*.*$"
;;             ;; "^\\*.*shell.*\\*.*$"
;;             ;; "^\\*.*terminal.*\\*.*$"
;;             ;; "^\\*.*vterm[inal]*.*\\*.*$"
;;             ;;
;;             ;; "\\*DAP Templates\\*$" dap-server-log-mode
;;             ;; "\\*ELP Profiling Restuls\\*" profiler-report-mode
;;             ;; "\\*Paradox Report\\*$" "\\*package update results\\*$" "\\*Package-Lint\\*$"
;;             ;; "\\*[Wo]*Man.*\\*$"
;;             ;; "\\*ert\\*$" overseer-buffer-mode
;;             ;; "\\*gud-debug\\*$"
;;             ;; "\\*lsp-help\\*$" "\\*lsp session\\*$"
;;             ;; "\\*quickrun\\*$"
;;             ;; "\\*tldr\\*$"
;;             ;; "\\*vc-.*\\**"
;;             ;; "\\*diff-hl\\**"
;;             ;; "^\\*macro expansion\\**"
;;             ;;
;;             ;; "\\*Agenda Commands\\*" "\\*Org Select\\*" "\\*Capture\\*" "^CAPTURE-.*\\.org*"
;;             ;; "\\*Gofmt Errors\\*$" "\\*Go Test\\*$" godoc-mode
;;             ;; "\\*docker-.+\\*"
;;             ;; "\\*prolog\\*" inferior-python-mode inf-ruby-mode swift-repl-mode
;;             ;; "\\*rustfmt\\*$" rustic-compilation-mode rustic-cargo-clippy-mode
;;             ;; rustic-cargo-outdated-mode rustic-cargo-run-mode
;;             ;; rustic-cargo-test-mode
;;             ))
;;
;;   ;; group by project.el project root, with fall back to default-directory
;;   ;; (setq popper-group-function #'popper-group-by-directory)
;;   ;; Match eshell, shell, term and/or vterm buffers
;;   ;; (setq popper-reference-buffers
;;   ;;       '("\\*Messages\\*"
;;   ;;         "\\*Async Shell Command\\*"))
;;   ;; (setq popper-mode-line "")
;;   )

;;; shell-pop

;; shell-pop-default-directory "~/src"
;; shell-pop-shell-type (cond
;;                        ((eq system-type 'gnu/linux)
;;                         '("vterm" "*vterm*" #'vterm))
;;                        (IS-WINDOWS '("eshell" "*eshell*" #'eshell))
;;                        (t '("terminal" "*terminal*"
;;                             (lambda () (term shell-pop-term-shell)))))

(use-package shell-pop
  :commands shell-pop
  :bind (("C-c t" . shell-pop))
  :config
  ;; The key sequence used to toggle the shell window.
  (setopt shell-pop-universal-key "C-c t")
  ;; (setopt shell-pop-shell-type '("vterm" "*vterm*"
  ;;                                (lambda ()
  ;;                                  (when (fboundp 'vterm)
  ;;                                    (let* ((vterm-shell shell-pop-term-shell))
  ;;                                      (vterm))))))

  (setopt shell-pop-shell-type '("eat" "*eat*"
                                 (lambda ()
                                   (when (fboundp 'eat)
                                     (eat shell-pop-term-shell)))))
  ;; (setopt shell-pop-shell-type '("ansi-term"
  ;;                                "*ansi-term*"
  ;;                                (lambda ()
  ;;                                  (ansi-term shell-pop-term-shell))))

  :init
  ;; (setq shell-pop-term-shell "/usr/bin/env bash")
  ;; (setq shell-pop-window-position "full")
  (setq shell-pop-window-position "bottom"
        shell-pop-full-span nil
        shell-pop-autocd-to-working-dir nil
        shell-pop-term-shell "tmux-session emacs"
        shell-pop-window-size 80
        shell-pop-restore-window-configuration t))

;;; shell-pop: Change the default directory to project directory

;; Ensure switching to insert mode
(defun my-shell-pop-evil-insert-state ()
  "Ensure the terminal is in char-mode and Evil is in insert state."
  ;; If using term/ansi-term, this lets keys pass to the shell
  ;; (when (and (fboundp 'term-char-mode)
  ;;            (derived-mode-p 'term-mode))
  ;;   (term-char-mode))

  ;; (my-save-all-buffers)

  ;; Fix issue that causes the cursor to move to the top-left of the screen
  (when (and (derived-mode-p 'vterm-mode)
             (fboundp 'vterm-reset-cursor-point))
    (vterm-reset-cursor-point))

  ;; Force Evil into insert state
  (when (and (bound-and-true-p evil-local-mode)
             (fboundp 'evil-insert-state))
    (evil-insert-state)))

(add-hook 'shell-pop-in-after-hook #'my-shell-pop-evil-insert-state)

;;; shell-pop: shell pop per project

(defun my-shell-pop-set-global-type (&rest _args)
  "Set `shell-pop-shell-type' as a global variable for the current project."
  (setq my-bash-lastdir-cache nil)
  (when (fboundp 'my-project-name)
    (let* ((proj-name (or (my-project-name) "misc"))
           (buf-name (format "*vterm:%s*" proj-name)))
      ;; (setopt shell-pop-shell-type
      ;;         (list "eat"
      ;;               buf-name
      ;;               `(lambda ()
      ;;                  (when (fboundp 'eat)
      ;;                    (let* ((bash-shell (executable-find "bash"))
      ;;                           (process-environment
      ;;                            (cons (format "SHELL=%s" bash-shell)
      ;;                                  process-environment))
      ;;                           (local-eat-shell
      ;;                            (format "tmux-session emacs-%s"
      ;;                                    (replace-regexp-in-string
      ;;                                     "[^a-z0-9]+" "-"
      ;;                                     (shell-quote-argument ,proj-name))))
      ;;                           (tmux-buffer (eat local-eat-shell))))))))
      ;; (setopt shell-pop-shell-type (list
      ;;                               "ansi-term"
      ;;                               buf-name
      ;;                               `(lambda ()
      ;;                                  (let* ((shell-cmd
      ;;                                          (format "tmux-session emacs-%s"
      ;;                                                  (replace-regexp-in-string
      ;;                                                   "[^a-z0-9]+" "-"
      ;;                                                   (shell-quote-argument ,proj-name)))))
      ;;                                    (ansi-term shell-cmd)))))
      (setopt shell-pop-shell-type
              (list "vterm"
                    buf-name
                    `(lambda ()
                       (let* ((bash-shell (executable-find "bash"))
                              (process-environment
                               (cons (format "SHELL=%s" bash-shell)
                                     process-environment))
                              (vterm-shell "bash")
                              (tmux-buffer (vterm ,buf-name)))))))

      ;; (setopt shell-pop-shell-type
      ;;         (list "vterm"
      ;;               buf-name
      ;;               `(lambda ()
      ;;                  (let* ((bash-shell (executable-find "bash"))
      ;;                         (process-environment
      ;;                          (cons (format "SHELL=%s" bash-shell)
      ;;                                process-environment))
      ;;                         (vterm-shell
      ;;                          (format "tmux-session emacs-%s"
      ;;                                  (replace-regexp-in-string
      ;;                                   "[^a-z0-9]+" "-"
      ;;                                   (shell-quote-argument ,proj-name))))
      ;;                         (tmux-buffer (vterm ,buf-name)))))))
      )))

(with-eval-after-load 'shell-pop
  ;; Apply the new global setting advice
  (advice-add 'shell-pop :before #'my-shell-pop-set-global-type))

;;; shell: Auto update lastdir

(defvar my-bash-lastdir-cache nil
  "In-memory cache to prevent unnecessary disk reads.")

(defvar my-bash-lastdir-file "~/.bash_lastdir")

(defun my-bash-lastdir-update (window-or-frame)
  "Update Bash lastdir, optimized to minimize disk I/O.
WINDOW-OR-FRAME is provided by `window-buffer-change-functions'."
  (let* ((win (if (framep window-or-frame)
                  (frame-selected-window window-or-frame)
                window-or-frame))
         (directory (with-current-buffer (window-buffer win)
                      (condition-case nil
                          (buffer-cwd)
                        (error
                         nil)))))
    (when (and directory
               (not (file-remote-p directory)))
      ;; If the cache is nil (e.g., on first run after startup), read the
      ;; current value from disk to maintain idempotency and prevent redundant
      ;; writes if the file already contains it.
      (when (null my-bash-lastdir-cache)
        (let ((file (expand-file-name my-bash-lastdir-file)))
          (when (file-regular-p file)
            (let ((coding-system-for-read 'utf-8-emacs)
                  (file-coding-system-alist nil))
              (with-temp-buffer
                (insert-file-contents file)
                (setq my-bash-lastdir-cache (buffer-string)))))))

      ;; Only write to disk if the directory differs from our cache
      (unless (equal directory my-bash-lastdir-cache)
        (let ((file (expand-file-name my-bash-lastdir-file))
              (coding-system-for-write 'utf-8-emacs)
              (write-region-annotate-functions nil)
              (write-region-post-annotation-function nil)
              (inhibit-quit t))
          (write-region directory nil file nil 'silent)
          (setq my-bash-lastdir-cache directory))))))

(defun my-bash-lastdir--on-focus-change ()
  "Clear the bash lastdir cache when Emacs loses focus."
  ;; `frame-focus-state' is available in Emacs 27+. We check it to ensure
  ;; we only clear the cache on focus out, not focus in.
  (when (or (not (fboundp 'frame-focus-state))
            (not (frame-focus-state)))
    (setq my-bash-lastdir-cache nil)))

;; Update lastdir
(add-hook 'window-buffer-change-functions #'my-bash-lastdir-update)

;; Register the focus handler, checking for Emacs 27+ support.
(if (boundp 'after-focus-change-function)
    (with-no-warnings
      (add-function :after after-focus-change-function
                    #'my-bash-lastdir--on-focus-change))
  ;; Emacs <= 26
  (with-no-warnings
    (add-hook 'focus-out-hook #'my-bash-lastdir--on-focus-change)))

;;; Term kill

;; Automatically close the buffer when the terminal session ends
;; TODO lightemacs
(defun my-term-close-on-exit (process _event)
  "Close the buffer when PROCESS finishes with EVENT."
  (when (memq (process-status process) '(exit signal))
    (kill-buffer (process-buffer process))))
(defun my-term-exec-hook ()
  "Attach the sentinel to the terminal process."
  (let ((proc (get-buffer-process (current-buffer))))
    (when proc
      (set-process-sentinel proc #'my-term-close-on-exit))))
(add-hook 'term-exec-hook #'my-term-exec-hook)

;;; Term preferences

;; ============================================================================
;; Terminal Color and Emulation Configuration
;; ============================================================================
;; This is the optimal configuration for ansi-term because it separates
;; color output capabilities from structural terminal rendering rules.
;;
;; 1. (setenv "COLORTERM" "truecolor")
;;    Modern command-line tools check this environment variable to determine
;;    color support. By explicitly setting it to "truecolor", you force external
;;    programs to output raw 24-bit RGB ANSI escape sequences, entirely
;;    bypassing the color limitations of the active terminfo profile. Emacs can
;;    natively parse and render these 24-bit codes.
;;
;; 2. (setq term-term-name "eterm-color")
;;    While COLORTERM handles the colors, the TERM variable dictates how
;;    applications draw UI elements, move the cursor, and render boxes. The
;;    ansi-term engine is hardcoded to understand the "eterm-color" control
;;    sequences. If you change this to "xterm-256color", applications like
;;    pinentry-curses will send xterm-specific Alternate Character Set (ACS)
;;    sequences. Because ansi-term cannot interpret xterm ACS sequences, it
;;    outputs garbage characters.
;;
;; Conclusion: This combination allows modern tools to push full 24-bit colors
;; while forcing curses applications to use the specific layout sequences that
;; the Emacs terminal engine was built to understand.
;;
;; ADVICE:
;; -------
;; The `ncurses-term' (Debian) package is useful for this purpose.
;; On Arch Linux, the equivalent package is simply ncurses.
;;
;; It provides:
;;
;; /usr/share/terminfo/x/xterm-direct
;; /usr/share/terminfo/x/xterm-direct256
;; /usr/share/terminfo/x/xterm+direct
;;
;; This xterm-direct file is exactly what Emacs 27.1 and newer versions rely on.
;; When you launch Emacs with TERM=xterm-direct, Emacs queries that specific
;; file, detects the RGB capability flag, and natively activates 24-bit direct
;; color mode without needing the custom xterm-emacs profile.
;;
;; Additionally, if you check the "e" directory in your list, you will find:
;;
;; /usr/share/terminfo/e/eterm-color
;;
;; This is the exact profile that Emacs's ansi-term requires to render its
;; layout and curses applications properly. While Debian usually includes
;; eterm-color in the base installation, having the full ncurses-term package
;; guarantees it is available and up to date.
;;
;; Therefore, installing ncurses-term provides the official system-level
;; definitions needed for true color. However, my previous recommendation
;; remains the same: simply exporting COLORTERM=truecolor in your shell profile
;; is a much better approach than changing your TERM variable to xterm-direct.
;; Changing your TERM to xterm-direct globally will often break color rendering
;; in other terminal multiplexers or applications that strictly expect standard
;; 256-color definitions.
;;
;; Emacs GUI
;; ---------
;; When you open M-x ansi-term inside GUI Emacs, you are starting an isolated
;; terminal emulator environment. The shell running inside that buffer faces the
;; exact same limitations as before: it relies on the TERM variable to
;; understand what the emulator can handle.
;;
;; Because of this, the Elisp configuration we established earlier is still
;; highly useful and applicable.
;;
;; (setq term-term-name "eterm-color"): This remains necessary. The ansi-term
;; engine inside GUI Emacs still needs subprocesses to send layout and
;; box-drawing sequences that it understands. If you change this, you will still
;; get the garbage characters in curses applications.
;; This guarantees that programs continue to send the specific structural layout
;; and cursor control sequences that the ansi-term engine understands. This
;; prevents display corruption in curses-based tools.
;;
;; (setenv "COLORTERM" "truecolor"): This remains the perfect solution for
;; colors. Modern CLI tools running inside your GUI ansi-term will see this
;; environment variable and output 24-bit color ANSI sequences. Because you are
;; using the GUI, Emacs will natively parse and render those colors beautifully
;; without any terminal constraints.
;; This forces modern command-line tools to emit raw 24-bit RGB ANSI escape
;; sequences. Emacs version 28 and newer natively parses and renders these
;; sequences inside terminal buffers.
;; ============================================================================
(setenv "COLORTERM" "truecolor")
(setq term-term-name "eterm-color")

;; Use /bin/sh (typically dash or ash) instead of bash for background
;; subprocesses to minimize startup overhead and reduce memory consumption
;; across frequent process forks.
(add-hook 'after-init-hook
          (lambda ()
            (when-let* ((executable (executable-find "dash")))
              (setq shell-file-name executable)
              (setenv "SHELL" shell-file-name))
            (when-let* ((executable (executable-find "sh")))
              (setq shell-file-name executable)
              (setenv "SHELL" shell-file-name))
            (when-let* ((executable (executable-find "bash")))
              (setq explicit-shell-file-name executable))))

(setq term-prompt-regexp "^[^#$%>\n]*[#$%>] *")

;; TODO adapt this one

;; Commands like ls --color=auto output raw ANSI color escape sequences (such as
;; \033[31m for red text). The function ansi-color-for-comint-mode-on intercepts
;; these raw codes and translates them into native Emacs text properties so they
;; display as colored text. If you do not enable this, your buffer will be
;; filled with unreadable bracketed codes instead of colors.
;;
;; Required for M-x shell: The standard shell-mode is based on comint-mode
;; (Command Interpreter). It is essentially a basic text buffer that sends and
;; receives text. It does not know how to parse terminal colors by default, so
;; it relies entirely on this hook to display them properly.
;;
;; Unnecessary for M-x ansi-term: Since ansi-term is a dedicated terminal
;; emulator, its internal engine handles ANSI color parsing automatically. The
;; hook will not affect `ansi-term' buffers.
;;
;; If you occasionally use M-x shell alongside ansi-term, keeping this line in
;; your configuration is recommended to ensure your basic shell buffers remain
;; readable.
(add-hook 'shell-mode-hook #'ansi-color-for-comint-mode-on)

;; (setq term-buffer-maximum-size 10000)

;;; vterm

;;; terminal: Usability

(defun my-better-terminal-buffer ()
  "Reduce unnecessary Emacs features in terminal buffers."
  ;; Disable transient mark mode in the terminal.
  ;; Performance benefit: Prevents Emacs from monitoring the mark ring and
  ;; continuously applying face overlays to highlight the active region, saving
  ;; CPU cycles when point moves or text is inserted rapidly.
  ;; TODO add this one
  (setq-local transient-mark-mode nil))

(add-hook 'term-mode-hook 'my-better-terminal-buffer t)
(add-hook 'vterm-mode-hook 'my-better-terminal-buffer t)
(add-hook 'eat-mode-hook 'my-better-terminal-buffer t)

;;; terminal: eat

;; (setq eat-shell "/usr/bin/env bash")

;;; terminal: Speed up

;; Limit vterm scrollback history to maintain high performance. As buffers grow
;; massive, Emacs's display engine and garbage collector slow down. Keeping the
;; buffer small prevents this lag. The default is 1000. Avoid increasing this to
;; 100000 to prevent severe slowdowns. Setting this to 0 disables scrollback
;; history entirely, which maximizes speed by eliminating the overhead of
;; managing and rendering historical output lines in the buffer.
(setq vterm-max-scrollback 0)

;; Removed: ("C-u" "C-g" "C-h" "C-l")
(setq vterm-keymap-exceptions '("C-w" "C-c" "C-x" "M-RET" "M-x" "M-o" "C-y"
                                "M-y")

      ;; If you prioritize pure speed over terminal aesthetics, you can instruct
      ;; vterm to skip rendering complex text properties. Why it speeds things
      ;; up: When vterm receives formatting escape sequences, it has to map them
      ;; to Emacs faces and apply text properties across regions of the buffer.
      ;; By disabling these, you bypass the C-to-Lisp face mapping calculations,
      ;; saving CPU cycles during rapid output.
      ;; vterm-disable-bold nil
      ;; vterm-disable-underline nil
      ;; vterm-disable-inverse-video nil

      ;; Prevent Cursor Blinking Overhead Why it speeds things up: A blinking
      ;; cursor requires Emacs to trigger a timer and redraw the cursor's glyph
      ;; twice a second. vterm sets this to t by default to ignore requests from
      ;; terminal applications to toggle blinking. Ensure you leave this set to
      ;; t.
      vterm-ignore-blink-cursor t)

;; (setq
;;  ;; eat-enable-yank-to-terminal t
;;  ;; eat-enable-directory-tracking t
;;  ;; eat-term-scrollback-size nil
;;  )

;; Prevent Emacs from aggressively resizing the terminal window when
;; minibuffers (like M-x or consult) open and close. This stops TUIs from
;; redrawing/flickering twice every time you use a minibuffer command.
;; (setq window-adjust-process-window-size-function
;;       #'window-adjust-process-window-size-smallest)

;; removed: (setq-local scroll-step 0)
;; removed: (setq-local echo-keystrokes 0)
;; This is Emacs's default value. Furthermore, because the script also sets
;; scroll-conservatively to most-positive-fixnum, Emacs's display engine
;; will completely ignore scroll-step anyway. It is dead code.
;; (setq-local hscroll-step 0)

;;; TODO
;; (setq vterm-max-scrollback 500)
(setq
 ;; eat-term-scrollback-size (* 64 1024)
 ghostel-max-scrollback (* 1024 1024))

;; TODO test this
;; (setq-local fringe-mode 0)

(setq
 ;; Use standard 'xterm-256color' instead of Eat's default 'eat-truecolor'. By
 ;; default, Eat advertises custom TERM names ('eat-truecolor', 'eat-256color')
 ;; which fail with "cannot initialize terminal type" errors if `eat.ti' has not
 ;; been compiled via `eat-compile-terminfo', as well as across remote SSH
 ;; sessions and sudo environments lacking the custom terminfo entry. Forcing
 ;; 'xterm-256color' ensures universal terminal compatibility everywhere while
 ;; preserving standard color capabilities and 24-bit direct color escapes.
 eat-term-name "xterm-256color"

 ;; Disable shell prompt status annotations in the window margin. Prevents Eat
 ;; from displaying exit code indicators (such as the default "0" or "X") beside
 ;; prompts, avoiding margin misalignment on multi-line prompts, visual clutter,
 ;; and the performance overhead of managing buffer overlays and correction
 ;; timers.
 ;; TODO lightemacs?
 eat-enable-shell-prompt-annotation nil

 ;; TODO lightemacs?
 ;; TODO article?
 eat-enable-shell-command-history nil

 ;; If you do not view images in the terminal, disable Sixel rendering.
 ;; Generating SVGs, XPMs, or text properties in Elisp for image data consumes
 ;; heavy CPU.
 eat-sixel-render-formats '(none))

;; USELESS: (setq-local scroll-margin 0)
(defun my-speed-up-terminal-buffer ()
  "Reduce unnecessary Emacs features in terminal buffers."
  ;; TODO enable?
  ;; (buffer-disable-undo)

  ;; Hide the mode-line
  ;; TODO lightemacs?
  (setq mode-line-format nil)

  ;; You are already setting truncate-lines to t. If you also set
  ;; auto-hscroll-mode to nil, Emacs will not automatically pan the window
  ;; horizontally when the cursor moves past the right edge of the screen.
  ;; Instead, the cursor will simply disappear out of bounds. To most users,
  ;; typing into a terminal and watching their cursor vanish feels like a bug.
  ;; (when term-p
  ;;   ;; Disable `hscroll-margin' in shell buffers to prevent visual jumping
  ;;   ;; when the cursor approaches the left or right edges of the window.
  ;;   (setq-local hscroll-margin 0))

  ;; TODO
  ;; Disable auto-composition-mode in the current buffer
  (when (fboundp 'auto-composition-mode)
    (auto-composition-mode -1))

  ;; (when (or eat-p term-p)
  ;;   ;; Suppress prompts for terminating active processes when closing
  ;;   (setq-local confirm-kill-processes nil))

  ;; Uncomment to disable scroll bars to save redisplay cycles
  (setq-local vertical-scroll-bar nil)
  (setq-local horizontal-scroll-bar nil)

  ;; (setq-local bidi-paragraph-direction 'left-to-right)
  ;; (setq-local bidi-inhibit-bpa t)

  ;; Evil users
  (remove-hook 'pre-command-hook 'evil--jump-hook t)
  (remove-hook 'post-command-hook 'evil--jump-handle-buffer-crossing t))

(add-hook 'term-mode-hook 'my-speed-up-terminal-buffer t)
(add-hook 'vterm-mode-hook 'my-speed-up-terminal-buffer t)
(add-hook 'eat-mode-hook 'my-speed-up-terminal-buffer t)
(add-hook 'ghostel-mode-hook 'my-speed-up-terminal-buffer t)

;;; terminal: Disable arrow

;; (add-hook 'term-mode-hook 'wizard-hide-truncation-and-continuation-indicators t)
;; (add-hook 'vterm-mode-hook 'wizard-hide-truncation-and-continuation-indicators t)
;; (add-hook 'eat-mode-hook 'wizard-hide-truncation-and-continuation-indicators t)

;;; ghostel

;; (use-package ghostel
;;   :bind (("C-c g" . ghostel)
;;          ("C-c p" . ghostel-project)
;;          ("C-c o" . ghostel-other))
;;   :commands (ghostel-project
;;              ghostel-other
;;              ghostel)
;;   ;; :custom
;;   ;; (ghostel-term "xterm-ghostty")
;;   ;; (ghostel-scroll-on-input t)
;;   ;; (ghostel-enable-url-detection t)
;;   ;; (ghostel-enable-file-detection t)
;;   ;; (ghostel-query-before-killing 'auto)
;;   ;; (ghostel-max-scrollback (* 5 1024 1024))
;;   ;; (ghostel-module-directory "~/.config/emacs/ghostel-bin/")
;;   ;; (ghostel-module-auto-install nil)
;;   ;; :config
;;   ;; (setq ghostel-shell-integration t)
;;   ;; (ghostel-sync-theme)
;;
;;   ;; (with-eval-after-load 'project
;;   ;;   (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t))
;;   ;;
;;   ;; (use-package ghostel-compile
;;   ;;   :bind (("C-c c" . ghostel-compile)
;;   ;;          ("C-c r" . ghostel-recompile)))
;;
;;   ;; (use-package ghostel-eshell
;;   ;;   :after eshell
;;   ;;   :config
;;   ;;   (add-hook 'eshell-load-hook #'ghostel-eshell-visual-command-mode))
;;   )

;; Evil-mode integration for tracking terminal state transitions
;; (use-package evil-ghostel
;;   :after (ghostel evil)
;;   :hook (ghostel-mode . evil-ghostel-mode)
;;   :custom
;;   ;; Configures the default entry state when initializing a new terminal buffer
;;   ;; Options include 'insert, 'normal, or 'emacs
;;   (evil-ghostel-initial-state 'insert)
;;
;;   ;; Dictates how the dynamic module handles the ESC key inside insert state
;;   ;; 'auto routes ESC to the shell if an alt-screen TUI (like vim) is running,
;;   ;; otherwise it switches the buffer frame to evil normal state.
;;   (evil-ghostel-escape 'auto))

;;; Lazily load buffers (TODO easysession)

(defvar-local my-lazy-load-buffer--filename nil)
(defvar-local my-lazy-load-buffer--window-start nil)
(defvar-local my-lazy-load-buffer--point nil)

(defun my-lazy-generate-file-restore-buffer (buffer-name
                                             filename
                                             point
                                             window-start)
  "Create BUFFER-NAME with a button to load FILENAME when activated.

This function creates a buffer named BUFFER-NAME that contains a button labeled
[Restore]. When the user activates this button, the buffer is replaced with the
contents of FILENAME using `find-file-noselect', and the window's point and
start position are restored to the values given by POINT and WINDOW-START.

If BUFFER-NAME already exists, an error is raised to prevent overwriting.

This is useful for deferred loading of file buffers, allowing the user to
explicitly trigger file loading only when desired."
  (interactive)
  (when (get-buffer buffer-name)
    (error "The buffer `%s' is not supposed to exist" filename))
  (let ((new-buffer (get-buffer-create buffer-name)))
    (with-current-buffer new-buffer
      (setq my-lazy-load-buffer--filename new-buffer)
      (setq my-lazy-load-buffer--window-start window-start)
      (setq my-lazy-load-buffer--point point)
      (insert (format-message "This window displayed `%s'.\n" filename))
      (when filename
        (insert-button
         "[Restore]" 'action
         (lambda (_button)
           (let ((window (selected-window))
                 (temporary-buffer (current-buffer)))
             (set-window-buffer window (find-file-noselect filename))
             (unless (eq (window-buffer) temporary-buffer)
               (kill-buffer temporary-buffer))
             (set-window-start window my-lazy-load-buffer--window-start t)
             (set-window-point window my-lazy-load-buffer--point))))
        (insert "\n"))
      (goto-char (point-min))
      (special-mode))))

;;; tab-bar: only display file visiting buffers

(defun custom-tab-valid-buffer-p (buf)
  "Return non-nil if BUF is visiting a file or is a `dired' buffer."
  (or (buffer-file-name (or (buffer-base-buffer buf) buf))
      (with-current-buffer buf
        (derived-mode-p 'dired-mode))))

(defun custom-tab-bar-tab-name ()
  "Return the name of the current or visible file-visiting buffer.
This prevents non-file buffers, such as popup shells or help windows, from
taking over the tab name. It keeps the tab-bar focused on the actual files you
are editing by falling back to another visible file buffer."
  (let ((current-buf (window-buffer (minibuffer-selected-window))))
    (cond
     ((or (one-window-p)
          (custom-tab-valid-buffer-p current-buf))
      (buffer-name current-buf))

     (t
      (catch 'found
        (dolist (win (window-list))
          (let ((buf (window-buffer win)))
            (when (custom-tab-valid-buffer-p buf)
              (throw 'found (buffer-name buf)))))
        ;; Fallback if no visible valid buffer is found
        (buffer-name current-buf))))))

(setq tab-bar-tab-name-function #'custom-tab-bar-tab-name
      tab-bar-new-tab-to 'right
      ;; Then keep the selected window as a single window on the new tab
      tab-bar-new-tab-choice 'window)


;;; le-undo-fu

;; Configure undo-fu-session to save a linear history instead of a full tree.
;; Since the workflow only requires standard undo and redo operations, storing
;; alternate branches (changes that were undone and diverged from) is
;; unnecessary.
;;
;; Enabling this setting provides two main benefits:
;; - Reduces disk storage requirements for the gzipped history files.
;; - Improves file loading performance by minimizing parsing time.
(setq undo-fu-session-linear t)

(with-eval-after-load 'le-undo-fu-session
  (setq undo-fu-session-incompatible-files
        '(;; ".*\\.age$"
          ;; "/\\.authinfo\\'"
          ;; "/\\.netrc\\'"
          ;; "/SQUASH_MSG\\'"
          ;; "/TAG_EDITMSG\\'"
          ;; "/PULLREQ_EDITMSG\\'"
          "^/tmp/"
          "^/var/tmp/")))

;;; diff-hl setup

(defun my-diff-hl-set-upstream-reference (&rest _)
  "Set `diff-hl-reference-revision' to the default branch's upstream.
This function uses `vc' to detect the default branch and its upstream (which
properly handles remote files over Tramp), applying the setting only if
`diff-hl-mode' is enabled."
  (interactive)
  (let (target-remote
        reference
        (file-name (buffer-file-name (buffer-base-buffer))))
    ;; Only proceed if the current directory is controlled by Git
    (when (and (fboundp 'vc-git-command)
               (eq (vc-backend file-name) 'Git))
      (with-temp-buffer
        ;; Determine the target remote (prefer 'upstream' over 'origin')
        (when (ignore-errors
                (vc-git-command (current-buffer) 0 nil "remote")
                t)
          (let ((remotes (split-string (buffer-string) "\n" t)))
            (setq target-remote (cond ((member "upstream" remotes) "upstream")
                                      ((member "origin" remotes) "origin")))))

        (when target-remote
          (erase-buffer)
          ;; Detect the default branch on the target remote
          (if (ignore-errors
                (vc-git-command (current-buffer) 0 nil
                                "symbolic-ref" "--short"
                                (format "refs/remotes/%s/HEAD" target-remote))
                t)
              (progn
                (goto-char (point-min))
                (when (looking-at "[^\n]+")
                  (setq reference (match-string 0))))
            ;; Fallback if remote HEAD is not set locally: look for main or
            ;; master
            (erase-buffer)
            (when (ignore-errors
                    (vc-git-command (current-buffer) 0 nil
                                    "branch" "-r" "--format=%(refname:short)")
                    t)
              (goto-char (point-min))
              (when (re-search-forward
                     (format "^%s/\\(main\\|master\\)$" target-remote) nil t)
                (setq reference (match-string 0))))))

        ;; Fallback to local main or master if no upstream reference was found
        (unless reference
          (erase-buffer)
          (let (current-branch)
            ;; Get the current local branch
            (when (ignore-errors
                    (vc-git-command (current-buffer) 0 nil
                                    "rev-parse" "--abbrev-ref" "HEAD")
                    t)
              (goto-char (point-min))
              (when (looking-at "[^\n]+")
                (setq current-branch (match-string 0))))
            ;; Only search for a fallback if the current branch is not main or
            ;; master
            (unless (member current-branch '("main" "master"))
              (erase-buffer)
              (when (ignore-errors
                      (vc-git-command (current-buffer) 0 nil
                                      "branch" "--format=%(refname:short)")
                      t)
                (goto-char (point-min))
                (when (re-search-forward "^\\(main\\|master\\)$" nil t)
                  (setq reference (match-string 0))))))))

      ;; Set the local variable and update diff-hl
      (when (called-interactively-p 'any)
        (message "Update Git reference to: %s" reference))

      (if (not reference)
          (setq-local diff-hl-reference-revision nil)
        (setq-local diff-hl-reference-revision reference)
        (when (and (bound-and-true-p diff-hl-mode)
                   (fboundp 'diff-hl-update))
          (diff-hl-update))))))

(defun my-setup-diff-hl-mode ()
  "Setup diff-hl mode if the buffer is backed by a suitable file."
  (when (and (fboundp 'diff-hl-mode)
             (not (bound-and-true-p diff-hl-mode)))
    (let ((file (buffer-file-name))
          expanded-file)
      (when (and file
                 (setq expanded-file (expand-file-name file))
                 (not (string= (file-name-nondirectory expanded-file) "todo.org"))
                 (not (and (bound-and-true-p diff-hl-disable-on-remote)
                           (file-remote-p expanded-file)))
                 (vc-backend expanded-file))
        ;; (git-gutter-mode 1)
        (diff-hl-mode 1)
        ;; (diff-hl-flydiff-mode 1)
        ))))

(with-eval-after-load 'diff-hl
  (if (fboundp 'diff-hl-set-reference-rev)
      (define-key diff-hl-mode-map (kbd "C-x v b") #'diff-hl-set-reference-rev)
    (error "Undefined: diff-hl-set-reference-rev"))
  ;; (advice-add 'diff-hl-mode :before #'my-diff-hl-set-upstream-reference)
  )

(defun my-diff-hl-add-local-hooks ()
  "Add `diff-hl' local hooks."
  (add-hook 'after-save-hook #'my-setup-diff-hl-mode nil t))

(add-hook-text-editing-modes 'my-diff-hl-add-local-hooks)

;; (setq
;;  ;; (setq-default diff-hl-reference-revision "origin/main")
;;  ;; diff-hl-ask-before-revert-hunk t
;;  ;; diff-hl-next-previous-hunk-auto-recenter nil
;;  ;; diff-hl-autohide-margin nil
;;  ;; diff-hl-bmp-max-width 16
;;  )

(setq diff-hl-disable-on-remote t)

;;; Lazy autorevert

(use-package lazy-autorevert
  :ensure nil
  :commands lazy-autorevert-mode
  :hook (lightemacs-on-first-file . lazy-autorevert-mode)
  :init
  (setq lazy-autorevert-debug nil))

;;; eldoc

(setq
 ;; eldoc-message-commands-table-size 63
 eldoc-idle-delay most-positive-fixnum
 ;; eldoc-documentation-strategy 'eldoc-documentation-compose-eagerly
 eldoc-documentation-strategy 'eldoc-documentation-default
 ;; eldoc-help-at-pt t
 ;; Prefer ElDoc's documentation buffer if it is displayed in some window.
 eldoc-echo-area-prefer-doc-buffer t
 ;; If non-nil, provide verbose help when a message has been truncated.
 eldoc-echo-area-display-truncation-message nil
 ;; eldoc-echo-area-prefer-doc-buffer nil
 eldoc-echo-area-use-multiline-p nil)

(defun my-setup-eldoc-mode ()
  "Setup eldoc mode."
  (unless (bound-and-true-p eldoc-mode)
    (setq-local eldoc-idle-delay 0.3)
    (eldoc-mode 1)))

(use-package eldoc
  :ensure nil
  :commands (global-eldoc-mode
             eldoc-mode)
  :hook ((lisp-interaction-mode . my-setup-eldoc-mode)
         (bash-ts-mode . my-setup-eldoc-mode)
         (sh-mode . my-setup-eldoc-mode)
         (emacs-lisp-mode . my-setup-eldoc-mode)
         (python-mode . my-setup-eldoc-mode)
         (python-ts-mode . my-setup-eldoc-mode)))

;;; pathaction

(defvar vterm-shell)
(defun pathaction-vterm (command name)
  "Run COMMAND in `vterm' named NAME."
  (if (require 'vterm nil t)
      (when (fboundp 'vterm)
        (let* ((inhibit-redisplay t)
               ;; Override the shell to run the command directly
               (vterm-shell command)
               (term-buffer (vterm name)))
          (pop-to-buffer term-buffer)
          term-buffer))
    (error "vterm is not available")))

(with-eval-after-load 'pathaction
  (if (fboundp 'pathaction-vterm)
      (setq pathaction-term-function #'pathaction-vterm)
    (error "Undefined: pathaction-vterm")))

;;; VC

(setq
 vc-git-log-switches '("--stat")

 ;; The function that is called by default is `vc-shrink-buffer-window',
 ;; which calls `shrink-window-if-larger-than-buffer' when BUFFER is visible.
 ;; This function shrinks height of WINDOW if its buffer doesn't need so many
 ;; lines. More precisely, shrink WINDOW vertically to be as small as possible,
 ;; while still showing the full contents of its buffer. WINDOW must be a live
 ;; window and defaults to the selected one.
 vc-diff-finish-functions nil
 vc-git-diff-switches '("--histogram"  ; Faster algorithm
                        "--stat"
                        "--textconv"

                        ;; "--ignore-cr-at-eol"

                        ;; Ignore changes in amount of white space.
                        ;; For example these would be considered the same:
                        ;; -foo    bar
                        ;; +foo bar
                        ;; "--ignore-space-change"

                        ;; Ignore all white space.
                        ;; "--ignore-all-space"
                        ;; "-w"

                        ;; Ignore changes whose lines are all blank.
                        ;; "--ignore-blank-lines"
                        )
 ;; Allow completing Git revisions from all refs, not only branches.
 vc-git-revision-complete-only-branches nil

 ;; Keep related changes together when generating changelogs.
 ;;
 ;; When you run `add-change-log-entry' or generate a changelog,
 ;; Emacs groups changes that belong to the same logical change together,
 ;; rather than scattering them across separate entries.
 ;;
 ;; This results in cleaner, more coherent changelog entries,
 ;; especially useful when editing multiple related files or making
 ;; several small fixes that belong to a single change.
 add-log-keep-changes-together t

 ;; Hide "up-to-date" messages in vc-dir buffers when reverting, reducing noise
 ;; (available since Emacs 31).
 vc-dir-hide-up-to-date-on-revert t)

;; TODO lightemacs?
(with-eval-after-load 'tramp
  (with-eval-after-load 'vc-hooks
    ;; Disable version control checks in directories where they are slow or
    ;; unnecessary. The regular expression combines three parts to match the
    ;; following cases:
    ;; 1. vc-ignore-dir-regexp: The default matches for network mounts (/net,
    ;;   /afs, SMB).
    ;; 2. tramp-file-name-regexp: Matches remote file paths accessed via TRAMP.
    ;; 3. "[/\\\\]node_modules": Matches third-party dependency directories.
    (setq vc-ignore-dir-regexp (format "%s\\|%s\\|%s"
                                       vc-ignore-dir-regexp
                                       tramp-file-name-regexp
                                       "[/\\\\]node_modules"))))

;;; sub-org

(with-eval-after-load 'org
  (require 'sub-org))

;;; Warnings

;; (unless (fboundp 'json-serialize)
;;   (warn "Native JSON is *not* available"))

(unless (and (fboundp 'native-comp-available-p)
             (native-comp-available-p))
  (warn "Native compilation is *not* available"))

;;; Fix bug eglot

;; bug
;; Debugger entered--Lisp error: (wrong-type-argument plistp [])
;; plist-member([] :signatures)
;; #f(compiled-function (jsonrpc-lambda-elem60) #<bytecode 0x18aa22ce94328fe6>)([])
;; apply(#f(compiled-function (jsonrpc-lambda-elem60) #<bytecode 0x18aa22ce94328fe6>) [])
;; #f(compiled-function (&rest args) #<bytecode -0xa6f0a72b5b6a9e6>)([])
;; jsonrpc--continue(#<eglot-lsp-server 10225dd2958d> (:local 46) (46 :textDocument/signatureHelp #f(compiled-function (&rest args) #<bytecode -0xa6f0a72b5b6a9e6>) #f(compiled-function (&rest args) #<bytecode 0x1888edcc420d31ab>) [nil 27345 33443 195038 nil #f(compiled-function () #<bytecode 0xd327e4ae85c53ab>) nil nil 888000 nil]) [] nil)
;; jsonrpc-connection-receive(#<eglot-lsp-server 10225dd2958d> (:jsonrpc "2.0" :id 46 :result []))
;; #f(compiled-function (conn msg) #<bytecode 0x3e5847037d9dbd2>)(#<eglot-lsp-server 10225dd2958d> (:jsonrpc "2.0" :id 46 :result []))
;; apply(#f(compiled-function (conn msg) #<bytecode 0x3e5847037d9dbd2>) (#<eglot-lsp-server 10225dd2958d> (:jsonrpc "2.0" :id 46 :result [])))
;; timer-event-handler([t 27345 33433 258006 nil #f(compiled-function (conn msg) #<bytecode 0x3e5847037d9dbd2>) (#<eglot-lsp-server 10225dd2958d> (:jsonrpc "2.0" :id 46 :result [])) nil 72000 nil])

;; (with-eval-after-load 'eglot
;;   ;; (defun eglot-hover-eldoc-function (cb &rest _ignored)
;;   ;;   "A member of `eldoc-documentation-functions', for hover.
;;   ;; CB is the callback function provided by ElDoc to display the documentation.
;;   ;; _IGNORED absorbs unused extra arguments from the hook."
;;   ;;   (when (eglot-server-capable :hoverProvider)
;;   ;;     (let ((buf (current-buffer)))
;;   ;;       (eglot--async-request
;;   ;;        (eglot--current-server-or-lose)
;;   ;;        :textDocument/hover (eglot--TextDocumentPositionParams)
;;   ;;        :success-fn (lambda (res)
;;   ;;                      (eglot--when-buffer-window buf
;;   ;;                        (if (or (null res) (vectorp res))
;;   ;;                            (funcall cb nil)
;;   ;;                          (eglot--dbind ((Hover) contents range) res
;;   ;;                            (let* ((info (unless (seq-empty-p contents)
;;   ;;                                           (eglot--hover-info contents range)))
;;   ;;                                   (pos (and info (string-match "\n" info))))
;;   ;;                              (while (and pos (get-text-property pos 'invisible info))
;;   ;;                                (setq pos (string-match "\n" info (1+ pos))))
;;   ;;                              (funcall cb info :echo pos))))))
;;   ;;        :hint :textDocument/hover))
;;   ;;     t))
;;
;;   (cl-defmacro eglot--lambda (cl-lambda-list &body body)
;;     "Function of args CL-LAMBDA-LIST for processing INTERFACE objects.
;;   Honor `eglot-strict-mode'.
;;   CL-LAMBDA-LIST is the destructuring lambda list.
;;   BODY contains the forms to execute."
;;     (declare (indent 1) (debug (sexp &rest form)))
;;     (let ((e (gensym "jsonrpc-lambda-elem")))
;;       `(lambda (,e)
;;          (let ((,e (if (equal ,e []) nil ,e)))
;;            (cl-block nil (eglot--dbind ,cl-lambda-list ,e ,@body))))))
;;
;;   (cl-defmacro eglot--dbind (vars object &body body)
;;     "Destructure OBJECT, binding VARS in BODY.
;;   VARS is ([(INTERFACE)] SYMS...)
;;   Honor `eglot-strict-mode'."
;;     (declare (indent 2) (debug (sexp form &rest form)))
;;     (when (fboundp 'eglot--check-dspec)
;;       (let ((interface-name (if (consp (car vars))
;;                                 (car (pop vars))))
;;             (object-once (make-symbol "object-once"))
;;             (fn-once (make-symbol "fn-once")))
;;         (cond (interface-name
;;                (eglot--check-dspec interface-name vars)
;;                `(let ((,object-once ,object))
;;                   (when (equal ,object-once []) (setq ,object-once nil))
;;                   (when ,object-once
;;                     (cl-destructuring-bind (&key ,@vars &allow-other-keys) ,object-once
;;                       (eglot--check-object ',interface-name ,object-once
;;                                            (memq 'enforce-required-keys eglot-strict-mode)
;;                                            (memq 'disallow-non-standard-keys eglot-strict-mode)
;;                                            (memq 'check-types eglot-strict-mode))
;;                       ,@body))))
;;               (t
;;                `(let ((,object-once ,object)
;;                       (,fn-once (lambda (,@vars) ,@body)))
;;                   (if (memq 'disallow-non-standard-keys eglot-strict-mode)
;;                       (cl-destructuring-bind (&key ,@vars) ,object-once
;;                         (funcall ,fn-once ,@vars))
;;                     (cl-destructuring-bind (&key ,@vars &allow-other-keys) ,object-once
;;                       (funcall ,fn-once ,@vars))))))))))

;;; Papyrus Help

(defvar papyrus-help-hook nil
  "Hook run after describing an Elisp symbol at point.
This hook is executed after the function
`papyrus-help-elisp-symbol-at-point' describes the symbol at point as a
variable or function. It can be used to perform additional actions, such as
updating the display, highlighting defined functions and variables...")

(defun papyrus-help-elisp-symbol-at-point ()
  "Describe the symbol at point as either a variable or a function.

This function determines whether the symbol at point is a variable or a
function. If the symbol is identified as a function or a variable exclusively,
it will automatically describe it. If both types are detected or neither is
detected, the user is prompted to choose whether to describe it as a variable or
a function.

After describing the symbol, if a help buffer is active, it will rename the help
buffer to include the name of the symbol.

The function displays messages if the symbol at point is not a variable or
function or if an invalid choice is made."
  (interactive)

  (let* ((symbol (symbol-at-point))
         (is-function (and symbol (fboundp symbol)))
         (is-variable (and symbol (boundp symbol)))
         (choice nil))

    ;; Automatically select function or variable if only one is at point,
    ;; otherwise ask the user.
    (cond
     (is-function
      (setq choice ?f))
     (is-variable
      (setq choice ?v))
     (t
      (setq choice (read-char "Describe (v)ariable or (f)unction? "))))

    ;; Handle the chosen option for describing a function or variable.
    (cond
     ((eq choice ?v)
      (describe-variable symbol))
     ((eq choice ?f)
      (describe-function symbol))
     ((not choice)
      (message "No function or variable at point."))
     (t
      (message
       "Invalid choice, press 'v' for variable or 'f' for function.")))

    (when (or (eq choice ?v)
              (eq choice ?f))
      (let ((help-buffer (get-buffer "*Help*")))
        (when help-buffer
          (with-current-buffer help-buffer
            (rename-buffer
             (format "*Help:%s*" (symbol-name symbol)) t)
            (run-hooks 'papyrus-help-hook)))))))

(defun my-setup-evil-papyrus-help ()
  "Setup papyrus help."
  (setq-local evil-lookup-func #'papyrus-help-elisp-symbol-at-point))

(add-hook 'emacs-lisp-mode-hook #'my-setup-evil-papyrus-help)

(add-hook 'papyrus-help-hook #'(lambda()
                                 (when (fboundp 'highlight-defined-mode)
                                   (highlight-defined-mode))
                                 (when (bound-and-true-p font-lock-mode)
                                   (font-lock-ensure))))

;;; Completion case

(setq
 completion-ignore-case nil
 read-buffer-completion-ignore-case t
 read-file-name-completion-ignore-case t

 ;; Control whether dabbrev searches should ignore case.
 ;; Any other non-nil version means case is not significant.
 ;; nil means case is significant.
 dabbrev-case-fold-search nil

 ;; Whether dabbrev applies the abbreviations's case pattern to the expansion.
 ;; A value of nil means preserve the expansion's case pattern.
 dabbrev-case-replace nil
 ;; (setq dabbrev-case-replace 'case-replace)

 orderless-smart-case t

 ;;; dabbrev

 dabbrev-check-all-buffers nil

 ;; It configures dabbrev (dynamic abbreviation expansion) to search only in the
 ;; current buffer when expanding abbreviations, instead of searching in other
 ;; buffers as well.
 ;; (setq dabbrev-check-other-buffers t)  ;; Default t

 ;; Set this variable to "\\sw" if you want ordinary words or "\\sw\\|\\s_" if
 ;; you want symbols (including characters whose syntax is "symbol" as well as
 ;; those whose syntax is "word"). The abbreviation is from point to the start
 ;; of the previous sequence of characters matching this variable.
 ;; (setq dabbrev-abbrev-char-regexp "\\sw\\|\\s_")

 ;; (dabbrev-ignored-buffer-names '("*Messages*" "*Ibuffer*"))
 ;; (dabbrev-limit 1000)
 dabbrev-case-distinction nil)

;; (setq dabbrev-check-other-buffers t)
;; (setq dabbrev-eliminate-newlines t)

;; :init
;;
;; (when (fboundp 'my-setup-dabbrev)
;;   (add-hook 'bash-ts-mode-hook #'my-setup-dabbrev)
;;   (add-hook 'sh-mode-hook #'my-setup-dabbrev)
;;   (add-hook 'php-mode-hook #'my-setup-dabbrev))

;;; embark fix

;; A new fix

(setq embark-collect-group-format "%s")

;; Fix 3
;; Print each group heading as a single-column row. Embark gives headings an
;; empty annotation column, so the default printer adds padding between the
;; title and the fold ellipsis. Omitting that column places the ellipsis
;; directly after the title while keeping annotations aligned on candidate rows.
(setq embark-collect-group-format "%s")
(defun my-embark-collect-print-entry (entry-id columns)
  "Print COLUMNS for ENTRY-ID, omitting padding after group titles."
  (let ((tabulated-list-format
         (if entry-id
             tabulated-list-format
           (vector (aref tabulated-list-format 0)))))
    (tabulated-list-print-entry entry-id columns)))
(defun my-embark-collect-setup-printer ()
  "Use compact group headings in the current Embark Collect buffer."
  (setq-local tabulated-list-printer #'my-embark-collect-print-entry))
(add-hook 'embark-collect-mode-hook #'my-embark-collect-setup-printer)

;; Fix 1
;; When enabled, this advice prevents Embark Collect from adding ... when the
;; candidate column is too narrow for a formatted label. After Embark builds the
;; rows, it measures each first-column label, including group headings, and
;; widens the column if any label exceeds its current width. Your group-heading
;; fix already handles headings. The advice also covers candidate labels that
;; gain text during formatting, such as multiline candidates with an appended
;; separator. It cannot restore text shortened earlier by the completion source.
;; As pasted, the code is commented out and has no effect.
;; (defun my-embark-collect-fit-labels (&rest _args)
;;   "Widen the candidate column to fit every formatted label.
;; Ignore _ARGS passed by `embark-collect--format-entries'."
;;   (let* ((column (aref tabulated-list-format 0))
;;          (width (nth 1 column)))
;;     (dolist (entry tabulated-list-entries)
;;       (let* ((cells (cadr entry))
;;              (label (car (aref cells 0))))
;;         (setq width (max width (string-width label)))))
;;     (setf (nth 1 column) width)))
;;
;; (with-eval-after-load 'embark
;;   (advice-add 'embark-collect--format-entries :after
;;               #'my-embark-collect-fit-labels))

;; Fix 2: Already applied
;; TODO https://github.com/oantolin/embark/issues/813
;;
;; Fix: Group titles in embark-collect buffers are aggressively truncated
;;
;; In `embark-collect' buffers with grouped candidates (e.g., search results
;; grouped by file path), group titles are heavily truncated with an ellipsis
;; despite ample horizontal space being available in the window.
;;
;; Inside `embark-collect--format-entries', `max-width' is dynamically
;; calculated to set the first column's width in `tabulated-list-format'. The
;; calculation iterates through candidates to determine the maximum
;; `string-width':
;;
;;   (setq max-width (max max-width (+ (string-width prefix)
;;                                      (string-width display))))
;;
;; However, the formatted group title string (constructed via
;; `embark-collect-group-format') is omitted from this `max-width' calculation.
;; Because `tabulated-list-mode' strictly enforces column bounds, any group
;; header longer than the longest candidate in that group gets truncated to match
;; the candidate column width.
;;
;; Steps to Reproduce:
;; 1. Run a search/completion command that yields short candidates across deep
;;    directory structures (e.g., matching a short symbol in a long file path).
;; 2. Run `embark-collect'.
;; 3. Observe that file path headers are truncated with "..." while most of
;;    the buffer window remains empty space.
;;
;; Expected Behavior:
;; The `max-width' calculation should include the `string-width' of group
;; headers so `tabulated-list-mode' allocates enough horizontal space to display
;; the full group title without artificial truncation.
;;
;; Proposed Workaround / Patch Logic:
;; Below is a temporary `:after' advice on `embark-collect--format-entries' that
;; recalculates `tabulated-list-format' after inspecting all generated entries
;; (including headers) in `tabulated-list-entries':

;; (defun my-embark-collect-fix-width-a (&rest _)
;;   "Advice to ensure group titles are not truncated in Embark Collect buffers."
;;   (when tabulated-list-format
;;     (let ((max-width (cadr (aref tabulated-list-format 0))))
;;       (dolist (entry tabulated-list-entries)
;;         (let* ((col (aref (cadr entry) 0))
;;                (text (if (listp col) (car col) col)))
;;           (setq max-width (max max-width (string-width text)))))
;;       (setq tabulated-list-format
;;             `[("Candidate" ,max-width t) ("Annotation" 0 t)]))))
;;
;; (with-eval-after-load 'embark
;;   (advice-add 'embark-collect--format-entries :after #'my-embark-collect-fix-width-a))

;;; current window only

(use-package single-window
  :commands single-window-mode
  :init
  (single-window-mode 1)

  ;; ediff
  ;;   (defun single-window--ediff-setup-windows (orig-fun &rest args)
  ;;     "Suspend `single-window-mode' during Ediff window setup.
  ;; Call ORIG-FUN with ARGS while the mode is temporarily disabled.
  ;; This ensures the mode is restored immediately after setup succeeds or fails."
  ;;     (let ((was-active single-window-mode))
  ;;       (when was-active
  ;;         (single-window-mode -1))
  ;;       (unwind-protect
  ;;           (apply orig-fun args)
  ;;         (when was-active
  ;;           (single-window-mode 1)))))
  ;; (with-eval-after-load 'ediff
  ;;   (advice-add 'ediff-setup-windows :around
  ;;               #'single-window--ediff-setup-windows))

  ;; TODO add this when the mode is disabled
  ;; (advice-remove 'ediff-setup-windows
  ;;                #'single-window--ediff-setup-windows)
  )

;;; workspace actions

(use-package workspace-actions
  :ensure nil
  :bind ("C-c a r" . workspace-actions-run)
  :init
  (setq workspace-actions-alist
        (list
         (cons "straight"
               (lambda ()
                 (find-file "~/src/dev/jc-dev/home/.emacs-data/etc/straight-profile.el")
                 (tab-new)
                 (find-file "~/src/dev/jc-dev/home/src/batchfetch.yaml")
                 (tab-new)
                 (find-file "~/src/dev/jc-dev/home/.emacs-use-package.d/lisp/local/config.el"))))))

;; Silence: Truncate long lines disabled
;; TODO: Should we execute it after inserting anything in the speller
(defun run-sync-spell-dict-if-exists ()
  "Run sync-spell-dict command if it exists."
  ;; Run the subprocess from the temporary directory so it can start even if the
  ;; buffer's working directory has been deleted.
  (let ((default-directory temporary-file-directory))
    (when (executable-find "sync-spell-dict")
      (call-process "sync-spell-dict" nil 0 nil))))

(add-hook 'kill-emacs-hook 'run-sync-spell-dict-if-exists)

;;; Flyspell and ispell Optimizations

(setq
 ;; Setting flyspell-mark-duplications-flag to nil prevents Flyspell from
 ;; reporting repeated words as errors. This eliminates duplicate-word detection,
 ;; so accidental repetitions such as "the the" are no longer reported.
 ;; Repeated-word detection is also not implemented when Flyspell checks large
 ;; regions.
 flyspell-mark-duplications-flag nil

 flyspell-large-region 500

 ;; TODO minimal emacs?
 flyspell-delay 1

 ;;; Sync dictionary

 ;; Set the ispell program name to aspell
 ;; (switching to aspell will generally offer better performance than ispell.)
 ispell-program-name "aspell"

 ;; Set the global default dictionary for the Ispell process.
 ispell-dictionary "en_US"

 ;; Configure Aspell's suggestion mode to "ultra", which favors very close
 ;; spelling and phonetic matches when generating suggestions.
 ispell-extra-args '("--sug-mode=ultra"))

(defun my-flyspell-prog-mode (&rest _args)
  "Enable `flyspell-prog-mode' with buffer-local Aspell arguments."
  ;; The --run-together flag instructs Aspell to accept words formed by
  ;; combining two or more valid dictionary words without spaces, treating the
  ;; resulting string as valid.
  ;;
  ;; This is excellent for source code. Code is heavily populated with
  ;; compound variable names and technical terms (e.g., filepath, buffername,
  ;; checkbox).
  ;; URL: https://www.jamescherti.com/emacs-spell-checker-flyspell-ispell-aspell/
  (make-local-variable 'ispell-extra-args)
  (dolist (item '("--run-together"
                  ;; "--ignore=2"
                  ;; "--run-together-min=3"
                  ;; "--run-together-limit=4"
                  ;; "--camel-case"
                  ))
    (add-to-list 'ispell-extra-args item))
  (flyspell-prog-mode))

;; The flyspell package is a built-in Emacs minor mode that provides on-the-fly
;; spell checking. It highlights misspelled words as you type, offering
;; interactive corrections.
;; URL: https://www.jamescherti.com/emacs-spell-checker-flyspell-ispell-aspell/
(defun my-flyspell-enable-appropriate-mode ()
  "Enable the appropriate Flyspell mode based on the current major mode.
Defers actual initialization to prevent blocking file loads."
  (let ((is-prog (derived-mode-p 'conf-mode
                                 'yaml-mode
                                 'yaml-ts-mode
                                 'ansible-mode
                                 'nxml-mode
                                 'sgml-mode))
        ;; Capture the buffer we are currently opening
        (buf (current-buffer)))
    ;; Wait 0.5 seconds of idle time before booting the heavy ispell process
    (run-with-idle-timer 1 nil
                         (lambda ()
                           ;; Ensure the buffer wasn't closed while we waited
                           (when (buffer-live-p buf)
                             (with-current-buffer buf
                               (if is-prog
                                   (my-flyspell-prog-mode)
                                 (flyspell-mode 1))))))))

;; Slow version
;; (defun my-flyspell-enable-appropriate-mode ()
;;   "Enable the appropriate Flyspell mode based on the current major mode."
;;   (if (derived-mode-p 'conf-mode 'yaml-mode 'yaml-ts-mode
;;                       'ansible-mode 'nxml-mode 'sgml-mode)
;;       (my-flyspell-prog-mode)
;;     (flyspell-mode 1)))

(add-hook 'prog-mode-hook #'my-flyspell-prog-mode)
(add-hook 'conf-mode-hook #'my-flyspell-enable-appropriate-mode)
(add-hook 'text-mode-hook #'my-flyspell-enable-appropriate-mode)

;; (defun my-setup-spell-checker ()
;;   "Setup `jinx-mode' or `flyspell-mode' depending on `my-spell-checker'."
;;   (when (and (not (derived-mode-p 'conf-mode))
;;              (not (derived-mode-p 'txt-file-mode)))
;;     (if (or (derived-mode-p 'markdown-mode)
;;             (derived-mode-p 'markdown-ts-mode)
;;             (derived-mode-p 'org-mode))
;;         ;; Other (e.g., Markdown)
;;         (let* ((file-name (buffer-file-name (buffer-base-buffer)))
;;                (file-name-downcase (when file-name
;;                                      (downcase file-name))))
;;           (when (and file-name-downcase
;;                      (or (string-suffix-p "/readme.md" file-name-downcase)
;;                          (string-suffix-p "/readme.org" file-name-downcase)
;;                          (string-suffix-p "/changelog.md" file-name-downcase)))
;;             ;; (run-with-idle-timer 1 nil #'jinx-mode 1)
;;             (if (eq my-spell-checker 'jinx)
;;                 (when (fboundp 'jinx-mode)
;;                   (require 'jinx)
;;                   (when (fboundp 'my-jinx-setup)
;;                     (my-jinx-setup))
;;                   (jinx-mode 1))
;;               (flyspell-mode 1))))
;;       ;; Prog
;;       (if (eq my-spell-checker 'jinx)
;;           (when (fboundp 'jinx-mode)
;;             (require 'jinx)
;;             (when (fboundp 'my-jinx-setup)
;;               (my-jinx-setup))
;;             (jinx-mode 1))
;;         (flyspell-prog-mode)
;;         ;; (when (or (derived-mode-p 'yaml-mode)
;;         ;;           (derived-mode-p 'yaml-ts-mode)
;;         ;;           (derived-mode-p 'ansible-mode))
;;         ;;   (flyspell-prog-mode))
;;         ))))

;; (add-hook 'prog-mode-hook #'my-setup-spell-checker)
;; (add-hook 'text-mode-hook #'my-setup-spell-checker)

;; ;; It defines the "en_US" spell-check dictionary locally, telling Emacs to use
;; ;; UTF-8 encoding, match words using alphabetic characters, allow apostrophes
;; ;; inside words, treat non-alphabetic characters as word boundaries, and pass
;; ;; -d en_US to the underlying spell-check program.
;; (setq ispell-local-dictionary-alist
;;       '(("en_US"
;;          "[[:alpha:]]"
;;          "[^[:alpha:]]"
;;          "[']"
;;          ;; When set to nil: A word can contain the defined "other characters"
;;          ;; (like an apostrophe), but only one at a time between valid word
;;          ;; characters. For example, FFmpeg's is parsed as a single word, but
;;          ;; if a typo like FFmpeg''s occurs, the parser will split it at the
;;          ;; consecutive apostrophes.
;;          ;;
;;          ;; When set to t: The parser allows multiple consecutive instances of
;;          ;; the defined "other characters" inside a word without breaking the
;;          ;; word boundary.
;;          ;;
;;          ;; For a standard English dictionary configuration, nil is the
;;          ;; correct and expected value, because standard English grammar does
;;          ;; not use consecutive apostrophes within a single word.
;;          nil
;;          ("-d" "en_US")
;;          nil
;;          utf-8)))

;; Configures Aspell's suggestion mode to "ultra", which provides more
;; aggressive and detailed suggestions for misspelled words.
;;
;; The language is set to "en_US" for US English, which can be replaced with
;; your desired language code (e.g., "en_GB" for British English, "de_DE" for
;; German).
;; (setq ispell-extra-args '(;; This flag changes the internal algorithm Aspell
;;                           ;; uses to find replacement words when it detects a
;;                           ;; typo. Aspell has multiple modes (ultra, fast,
;;                           ;; normal, and bad-spellers).
;;                           ;;
;;                           ;; Benefits:
;;                           ;; Zero UI Blocking: It prioritizes execution speed
;;                           ;; above all else. When Flyspell requests suggestions,
;;                           ;; Aspell returns them instantly. This prevents the
;;                           ;; single-threaded Emacs UI from locking up while you
;;                           ;; are typing.
;;                           ;; Lower CPU Usage: It prevents Emacs from spiking
;;                           ;; your CPU when running bulk checks over large
;;                           ;; files.
;;                           ;;
;;                           ;; Drawbacks:
;;                           ;; Reduced Accuracy: Because the search algorithm is
;;                           ;; shallow, it is less forgiving of heavy typos or
;;                           ;; phonetic mistakes. If a word is severely
;;                           ;; misspelled, the correct replacement might not
;;                           ;; appear in the generated suggestion list.
;;                           "--sug-mode=ultra"
;;                           ;; Ignore 1 and 2 characters words
;;                           "--ignore=3"
;;                           ;; "--ignore-case"
;;                           ;; This flag instructs Aspell to accept words formed
;;                           ;; by combining two or more valid dictionary words
;;                           ;; without spaces, treating the resulting string as
;;                           ;; valid.
;;                           ;;
;;                           ;; Benefits: Excellent for Source Code: Code is
;;                           ;; heavily populated with compound variable names
;;                           ;; and technical terms (e.g., filepath, buffername,
;;                           ;; checkbox). This flag stops the spell checker from
;;                           ;; highlighting every combined word as an error,
;;                           ;; significantly reducing false positives and visual
;;                           ;; noise in your programming buffers.
;;                           ;;
;;                           ;; Drawback: Masks Real Typos in Prose: It makes the
;;                           ;; spell checker too lenient for standard text or
;;                           ;; markdown files. If you accidentally miss a space
;;                           ;; while typing regular sentences (e.g., typing
;;                           ;; "andthe" instead of "and the"), Aspell will
;;                           ;; consider it a valid run-together string and fail
;;                           ;; to flag the typo.
;;                           ;; "--run-together"
;;                           "--lang=en_US"))


;; If non-nil, add correction to abbreviation table.
;; (setq flyspell-abbrev-p nil)
;; (setq flyspell-use-global-abbrev-table-p t)

;; (with-eval-after-load 'flyspell
;;   ;; Remove strings from Flyspell
;;   (setq flyspell-prog-text-faces (delq 'font-lock-string-face
;;                                        flyspell-prog-text-faces))
;;
;;   ;; Remove doc from Flyspell
;;   (setq flyspell-prog-text-faces (delq 'font-lock-doc-face
;;                                        flyspell-prog-text-faces)))



;; TODO use this to ignore emacs symbols
;; (defun my-flyspell-ignore-short-words (beg end _info)
;;   "Instruct Flyspell to ignore words with 3 or fewer characters."
;;   (<= (- end beg) 3))
;;
;; (add-hook 'flyspell-incorrect-hook #'my-flyspell-ignore-short-words)


;; (add-hook 'text-mode-hook
;;            #'(lambda()
;;                (setq-local ispell-extra-args
;;                            (remove "--run-together" ispell-extra-args))))

;; (defun my-ispell-perl-mode-setup ()
;;   "Remove the --run-together argument from Aspell in text modes."
;;   (setq-local ispell-extra-args (append '("--mode=perl") ispell-extra-args)))
;; (add-hook 'bash-ts-mode-hook #'my-ispell-perl-mode-setup)
;; (add-hook 'sh-mode-hook #'my-ispell-perl-mode-setup)

;;; Aspell quiet

;; TODO lightemacs

(define-advice ispell-init-process (:around (orig-fn &rest args) quiet)
  "Run `ispell-init-process' with the variable `inhibit-message' bound to t.

This prevents messages such as
\='Starting new Ispell process aspell with en_US dictionary...done\='
from appearing in the echo area.

ORIG-FN is the original `ispell-init-process' function.
ARGS are the arguments passed to ORIG-FN."
  (let ((inhibit-message t))
    (apply orig-fn args)))

;;; benchmark init

;; (use-package benchmark-init
;;   :ensure nil
;;   :commands (benchmark-init/activate
;;              benchmark-init/deactivate)
;;   :config
;;   (require 'benchmark-init-modes))

;;; corfu history

;; (with-eval-after-load 'corfu
;;   (when lightemacs-corfu-add-to-savehist
;;     (with-eval-after-load 'savehist
;;       (add-to-list 'savehist-additional-variables 'corfu-history)))
;;
;;   ;; Corfu: Corfu candidate lists are typically shorter, so its default sorting
;;   ;; is simpler. To get it to sort by recency, you must explicitly enable
;;   ;; corfu-history-mode.
;;   ;;
;;   ;; Comparison with Corfu Prescient: While corfu-history sorts purely by
;;   ;; recency (your most recent selection goes to the top), Prescient tracks both
;;   ;; recency and frequency. With corfu-history, selecting a rare candidate once
;;   ;; will immediately place it above your most frequently used candidates.
;;   ;; Prescient prevents this by keeping high-frequency candidates near the top
;;   ;; even if they were not the absolute last item selected.
;;   (defun my-enable-corfu-history ()
;;     "Load `corfu-history' and enable `corfu-history-mode'."
;;     (require 'corfu-history)
;;     (unless (fboundp 'corfu-history-mode)
;;       (error "Library corfu-history does not define corfu-history-mode"))
;;     (corfu-history-mode 1))
;;
;;   (lightemacs-module-hooks corfu-history
;;     my-enable-corfu-history '()))

;;; require blocks ops

(with-eval-after-load 'evil
  (require 'my-evil-blockops))

;;; recentf add files on buffer change

(defvar lightemacs-recentf-track-switch-to-buffer nil
  "Non-nil means track buffer switches and add the visited file to `recentf'.
When enabled, switching to a buffer visiting a file automatically
adds that file to the recentf list.")

;; Add file at the beginning of the recent list after switching buffer.
;; The global window hook supplies the affected frame at redisplay time.
(defun lightemacs-recentf--add-file-on-buffer-change (frame)
  "Record files newly displayed in the ordinary windows of FRAME."
  (when
      (and (fboundp 'recentf-add-file) (bound-and-true-p recentf-mode))
    ;; Visit the selected window last so its file takes precedence.
    (dolist (window (nreverse (window-list frame 'nomini)))
      (let ((buffer (window-buffer window)))
        (unless (eq buffer (window-old-buffer window))
          (let ((file (buffer-file-name (or (buffer-base-buffer buffer)
                                            buffer))))
            (when
                file
              (recentf-add-file file))))))))

(when lightemacs-recentf-track-switch-to-buffer
  (add-hook 'window-buffer-change-functions
            #'lightemacs-recentf--add-file-on-buffer-change))

;;; Bug testing

;; (defvar my-point-watch--last-point nil
;;   "Last recorded point position in the watched buffer.")
;;
;; (defvar my-point-watch--last-buffer nil
;;   "Last recorded buffer.")
;;
;; (defun my-point-watch--check (stage)
;;   "Log when `point` shifts unexpectedly during STAGE."
;;   (let ((current-buf (current-buffer))
;;         (current-pt (point)))
;;     (if (and (eq current-buf my-point-watch--last-buffer)
;;              my-point-watch--last-point
;;              (/= current-pt my-point-watch--last-point)
;;              (not (memq this-command
;;                         '(self-insert-command
;;                           next-line
;;                           previous-line
;;                           evil-forward-char
;;                           ;; evil-backward-word-begin
;;                           ;; evil-forward-word-begin
;;                           ;; evil-backward-WORD-begin
;;                           ;; evil-forward-WORD-begin
;;                           evil-backward-char
;;                           evil-insert-line
;;                           evil-append-line
;;                           evil-open-below
;;                           evil-open-above
;;                           evil-next-line
;;                           evil-previous-line
;;                           evil-normal-post-command))))
;;         (message "[point-watch:%s] buf=%s pt: %s -> %s cmd=%S last=%S"
;;                  stage
;;                  (buffer-name current-buf)
;;                  my-point-watch--last-point
;;                  current-pt
;;                  this-command
;;                  last-command))
;;     (setq my-point-watch--last-buffer current-buf
;;           my-point-watch--last-point current-pt)))
;;
;; (defun my-point-watch--post-cmd ()
;;   "Run point check after commands."
;;   (my-point-watch--check "post-cmd"))
;;
;; (defun my-point-watch--timer-tick ()
;;   "Run point check on a short repeating timer."
;;   (my-point-watch--check "timer"))
;;
;; (defvar my-point-watch--timer
;;   (run-with-timer 0.2 0.2 #'my-point-watch--timer-tick)
;;   "Timer used to detect point jumps outside commands.")
;;
;; (add-hook 'post-command-hook #'my-point-watch--post-cmd 99)

;;; DISABLED: vterm-toggle

;; (use-package vterm-toggle
;;   :commands vterm-toggle
;;   :bind (("<f2>" . vterm-toggle))
;;   :init
;;   (add-to-list 'display-buffer-alist
;;                '("^\\*vterm"
;;                  (display-buffer-reuse-window display-buffer-at-bottom)
;;                  (window-height . 80)))
;;   ;; :config
;;   ;; ;; vterm-toggle: Change the default directory
;;   ;; (defun my-around-vterm-toggle (fn &rest args)
;;   ;;   "FN is the advised function. ARGS are the function arguments."
;;   ;;   (with-temp-buffer
;;   ;;     (insert (expand-file-name default-directory))
;; Force Emacs to read and write the exact internal byte representation
;; of the text without attempting any implicit encoding or decoding
;; conversions.
;;   ;;     (let ((coding-system-for-write 'utf-8-emacs)
;;   ;;           (write-region-annotate-functions nil)
;;   ;;           (write-region-post-annotation-function nil))
;;   ;;       (write-region (point-min) (point-max) "~/.bash_lastdir" nil 'silent)))
;;   ;;   (apply fn args))
;;   ;; (advice-add 'vterm-toggle :around #'my-around-vterm-toggle)
;;   ;;
;;   ;; ;; Inject tmux session on creation
;;   ;; (defun my-vterm-toggle-tmux-setup (orig-fun &rest args)
;;   ;;   "Inject tmux command when a new vterm buffer is created."
;;   ;;   (let* ((buffer-name (or (car args) vterm-buffer-name))
;;   ;;          (buffer-exists (get-buffer buffer-name))
;;   ;;          (buf (apply orig-fun args)))
;;   ;;     (unless buffer-exists
;;   ;;       (with-current-buffer buf
;;   ;;         (vterm-send-string "exec tmux-session emacs")
;;   ;;         (vterm-send-string "\n")
;;   ;;         (vterm-send-return)))
;;   ;;     buf))
;;   ;; (advice-add 'vterm-toggle--new :around #'my-vterm-toggle-tmux-setup)
;;   ;;
;;   ;; ;; Ensure switching to insert mode
;;   ;; (defun my-vterm-toggle-to-insert-state ()
;;   ;;   "Ensure the terminal is in char-mode and Evil is in insert state."
;;   ;;   ;; If using term/ansi-term, this lets keys pass to the shell
;;   ;;   ;; (when (and (fboundp 'term-char-mode)
;;   ;;   ;;            (derived-mode-p 'term-mode))
;;   ;;   ;;   (term-char-mode))
;;   ;;
;;   ;;   (my-save-all-buffers)
;;   ;;
;;   ;;   ;; Force Evil into insert state
;;   ;;   (when (fboundp 'evil-insert-state)
;;   ;;     (evil-insert-state))
;;   ;;
;;   ;;   ;; Fix issue that causes the cursor to move to the top-left of the screen
;;   ;;   (when (and (derived-mode-p 'vterm-mode)
;;   ;;              (fboundp 'vterm-reset-cursor-point))
;;   ;;     (vterm-reset-cursor-point)))
;;   ;;
;;   ;; (add-hook 'vterm-toggle-show-hook #'my-vterm-toggle-to-insert-state)
;;   )

;;; DISABLED: olivetti

;; perfect-margin: Specifically built to play nicely with tools that live on the
;; edges of your windows, such as line numbers, minimap, and treemacs. It
;; dynamically calculates the margins to keep the text centered without
;; displacing these side-pane elements.
;;
;; olivetti: Sometimes struggles with side-pane elements. For example, if you
;; enable line numbers, Olivetti might push them into the middle of the screen
;; right next to the text block, which can look jarring.
;; (use-package olivetti
;;   ;; :if (display-graphic-p)
;;   :commands olivetti-mode
;;   :init
;;   (setq olivetti-body-width 110)
;;   (setq olivetti-minimum-body-width 60)
;;
;;   ;; Removes the default `visual-line-mode'
;;   (setq olivetti-mode-on-hook nil)
;;
;;   :preface
;;   (defun my-setup-olivetti-mode ()
;;     "Setup `olivetti-mode'."
;;     (when (derived-mode-p 'ibuffer-mode)
;;       (setq-local olivetti-body-width 150))
;;
;;     ;; This ensures that olivetti works well with session managers such as
;;     ;; easysession.
;;     (if (bound-and-true-p easysession-load-in-progress)
;;         (run-with-idle-timer
;;          0 nil
;;          #'(lambda()
;;              (unless (bound-and-true-p olivetti-mode)
;;                (olivetti-mode 1))))
;;       (olivetti-mode 1)))
;;
;;   :init
;;   (with-eval-after-load 'consult
;;     (add-hook 'consult-preview-allowed-hooks #'my-setup-olivetti-mode))
;;   (add-hook 'find-file-hook #'my-setup-olivetti-mode)
;;   (add-hook 'dired-mode-hook #'my-setup-olivetti-mode)
;;   (add-hook 'ibuffer-mode-hook #'my-setup-olivetti-mode)
;;   ;; (add-hook 'text-mode-hook #'my-setup-olivetti-mode)
;;   ;; (add-hook 'prog-mode-hook #'my-setup-olivetti-mode)
;;   )

;;; DISABLED: exec file form shell

;;; DISABLED: Perfect margin

;; Buggy
;; (use-package perfect-margin
;;   :ensure t
;;   :init
;;   (setq perfect-margin-visible-width 100)
;;   ;; auto-center everything --i.e., do not ignore any kind of windows
;;   (setq perfect-margin-ignore-filters '(window-minibuffer-p))
;;   (setq perfect-margin-ignore-regexps '(
;;                                         "^minibuf"
;;                                         ;; "^[[:space:]]*\\*"
;;                                         ))
;;   :hook
;;   (lightemacs-after-init . perfect-margin-mode))

;;; DISABLED: visual-fill-column

;; (use-package visual-fill-column
;;   :commands visual-fill-column-for-vline
;;   ;; :hook
;;   ;; (
;;   ;;  ;; (visual-line-mode .  visual-fill-column-for-vline)
;;   ;;  ;; (prog-mode . visual-line-mode)
;;   ;;  ;; (text-mode . visual-line-mode)
;;   ;;
;;   ;;  (prog-mode . visual-fill-column-mode)
;;   ;;  (text-mode . visual-fill-column-mode)
;;   ;;  ((markdown-mode org-mode) . (lambda()
;;   ;;                              (setq fill-column 120))))
;;
;;   :custom
;;   ;; Global settings
;;   (visual-fill-column-center-text nil)
;;   (visual-fill-column-enable-sensible-window-split t)
;;   ;; :config
;;   ;; TODO does this replace my config?
;;   ;; THIS DOES NOT WORK
;;   ;; Fix for text scaling (C-x C-+ / C-x C--)
;;   ;; (advice-add 'text-scale-adjust :after #'visual-fill-column-adjust)
;;   )

;;; DISABLED: auto save

;; TODO find a better way
;; (defvar-local auto-recover-prompted nil
;;   "Flag to prevent infinite recovery loops.")
;; (defun auto-recover-prompt-on-visit ()
;;   "Prompt to recover the auto-save file if it is newer."
;;   (remove-hook 'find-file-hook #'auto-recover-prompt-on-visit)
;;   (let ((auto-save-file (make-auto-save-file-name)))
;;     ;; Check if we have already prompted and ensure we are not currently
;;     ;; reverting
;;     ;; let ((find-file-hook (seq-remove
;;     ;;                      ;; This prevents an infinite loop
;;     ;;                      (lambda(hook)
;;     ;;                        (when (eq hook 'auto-recover-prompt-on-visit)
;;     ;;                          t))
;;     ;;                      find-file-hook)))
;;     (when (and buffer-file-name
;;                (not (buffer-base-buffer))
;;                (not auto-recover-prompted)
;;                (not revert-buffer-in-progress-p)
;;                (file-exists-p auto-save-file)
;;                (file-newer-than-file-p auto-save-file buffer-file-name))
;;       ;; Set the flag to true immediately so it cannot fire again for this
;;       ;; buffer
;;       (setq auto-recover-prompted t)
;;       (run-with-timer
;;        0 nil
;;        (lambda (buf)
;;          (when (buffer-live-p buf)
;;            (with-current-buffer buf
;;              (when (y-or-n-p
;;                     (format
;;                      "An auto-save file is newer than '%s'. Start recovery? "
;;                      buffer-file-name))
;;                (call-interactively #'recover-this-file)))))
;;        (current-buffer)))))
;;
;; (add-hook 'find-file-hook #'auto-recover-prompt-on-visit 90)

;;; DISABLED: vertico postframe

;; Too slow
;; (unless IS-MAC
;;   (use-package vertico-posframe
;;     :after vertico
;;     :commands vertico-posframe-mode
;;     :custom
;;     (vertico-posframe-poshandler #'posframe-poshandler-frame-bottom-right-corner)
;;     :init
;;     (add-hook 'vertico-mode-hook #'vertico-posframe-mode)
;;
;;     (setq vertico-posframe-parameters
;;           '((left-fringe . 8)
;;             (right-fringe . 8)))
;;
;;     (setq vertico-posframe-height 11
;;           vertico-posframe-width 100)
;;
;;     ;; vertico-posframe-parameters '((left-fringe . 20)
;;     ;;                               (right-fringe . 20))
;;     ;; vertico-posframe-border-width 2
;;     ;; vertico-posframe-min-height 2
;;     ;; (vertico-posframe-mode 1)
;;     ))

;;; DISABLED: embark / vertico

;; By lowering the number of candidates Vertico displays, Marginalia has less
;; work to do on every keystroke.
(setq vertico-count 15)

;; Marginalia computes annotations on the fly and stores them in a hash table to
;; prevent recalculation when you scroll back and forth. The default cache size
;; is defined as (defvar marginalia--cache-size 100). If vertico-count is high
;; or if you scroll rapidly through M-x, Emacs will continuously evict and
;; recompute docstrings. Increasing this limit reduces CPU cycles spent on
;; string manipulation.
(setq marginalia--cache-size 1024)

(with-eval-after-load 'marginalia
  ;; The marginalia-annotate-local-file function calls file-attributes
  ;; synchronously, which hits the disk for every visible file candidate. The
  ;; variable marginalia-remote-file-regexps prevents this for Tramp paths, but it
  ;; does not account for slow local mounts (such as NFS, SSHFS, or WSL /mnt/
  ;; drives). You can append your slow paths to this list to force Marginalia to
  ;; skip disk checks for them.
  (add-to-list 'marginalia-remote-file-regexps "\\`/mnt/")

  ;; The marginalia--library-doc function executes synchronous shell commands
  ;; (gzip -c -q -d %s | head -n1 or head -n1 %s) to parse docstrings from files
  ;; in your load-path. If you have a large Emacs configuration or many installed
  ;; packages, M-x find-library will freeze the UI while this cache is generated.
  ;; If you frequently search libraries and experience hangs, disable the library
  ;; annotator entirely:
  (setq marginalia-annotators
        (assq-delete-all 'library marginalia-annotators))

  ;; Remove all file annotations completely (including the size, permissions,
  ;; date, and owner).
  (setq marginalia-annotators (assq-delete-all 'file marginalia-annotators))

  ;; When searching for files in large repositories via project-find-file,
  ;; marginalia-annotate-project-file expands the absolute path and queries file
  ;; attributes (size, modification time, owner) for every visible file. Removing
  ;; this specific annotator eliminates filesystem bottlenecks while keeping
  ;; Marginalia active for buffers and commands.
  (setq marginalia-annotators (assq-delete-all 'project-file marginalia-annotators)))

;; (use-package vertico-buffer
;;   :ensure nil
;;   :commands (vertico-buffer-mode
;;              vertico-buffer--redisplay)
;;   :hook (vertico-mode . vertico-buffer-mode)
;;
;;   ;; causes issues, maybe also because of stillness-mode
;;   ;; :preface
;;   ;; (defun my-fit-minibuffer-to-content (win)
;;   ;;   "Try to fit the minibuffer window height to its content before redisplay."
;;   ;;   (ignore-errors
;;   ;;     (fit-window-to-buffer win)))
;;   ;;
;;   ;; :config
;;   ;; ;; TODO: Make it grow only
;;   ;; (advice-add #'vertico-buffer--redisplay
;;   ;;             :after #'my-fit-minibuffer-to-content)
;;
;;   :init
;;   (setq vertico-buffer-display-action '((display-buffer-at-bottom)
;;                                         (window-height . 0.4))))

;; (require 'vertico-multiform)
;; (vertico-multiform-mode 1)
;; ;; Force all Vertico sessions to use the 'buffer' display style
;; (setq vertico-multiform-commands
;;       '((t buffer)))

;; Lightemacs?
;; (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)

;; is this good?
;; (setq display-buffer-alist
;;       '(("\\*vertico\\*"
;;          (display-buffer-reuse-window
;;           display-buffer-at-bottom)
;;          (window-height . 0.5)
;;          (preserved-parameters . (window-height)))))

;;   ;; (defun my-update-consult-async-settings (&rest _)
;;   ;;   (if (string= (battery-angel-get-charging-state) "AC")
;;   ;;       (setq consult-async-input-debounce 0.02
;;   ;;             consult-async-input-throttle 0.05
;;   ;;             consult-async-refresh-delay 0.02)
;;   ;;     (setq consult-async-input-debounce 0.2
;;   ;;           consult-async-input-throttle 0.5
;;   ;;           consult-async-refresh-delay 0.2)))
;;
;;   ;; (my-update-consult-async-settings)
;;
;;   ;; (advice-add 'consult-ripgrep :before #'my-update-consult-async-settings)
;;   ;; (advice-add 'consult-fd :before #'my-update-consult-async-settings)
;;   ;; (advice-add 'consult-recent-file :before #'my-update-consult-async-settings)
;;
;;   ;; (with-eval-after-load 'evil
;;   ;;   (evil-define-key '(insert normal) consult-async-map (kbd "M-s") 'consult-history))
;;   )

;;; DISABLED: git gutter

;; NOTE: This causes encoding bugs.

;; (use-package git-gutter
;;   :commands (git-gutter-mode)
;;
;;   :init
;;   (setq git-gutter:modified-sign " "
;;         git-gutter:added-sign "+"
;;         git-gutter:deleted-sign "-"
;;         git-gutter:ask-p nil
;;         git-gutter:diff-option "-w"
;;         git-gutter:handled-backends '(git)
;;         git-gutter:disabled-modes '(image-mode fundamental-mode pdf-view-mode)
;;         git-gutter:hide-gutter nil
;;         ;; git-gutter:visual-line t        ; Better for wrapped lines
;;         git-gutter:update-interval 2
;;         git-gutter:verbosity 0)
;;
;;   :config
;;   (global-set-key (kbd "C-x v n") 'git-gutter:next-hunk)
;;   (global-set-key (kbd "C-x v p") 'git-gutter:previous-hunk)
;;   (global-set-key (kbd "C-x v c") 'git-gutter:clear-gutter)
;;
;;
;;   (global-set-key (kbd "C-x v p") 'git-gutter:popup-hunk)
;;   (global-set-key (kbd "C-x v r") 'git-gutter:revert-hunk))
;;
;; (use-package git-gutter-fringe
;;   :after git-gutter
;;   :init
;;   (setq git-gutter-fr:side 'left-fringe))

;;; DISABLED: savefold

;; TODO kill emacs hook issue when editing .asc file, it asks for the password

;; (use-package savefold
;;   :init
;;   ;; Removed org (buggy)
;;   (setq savefold-backends '(outline hideshow treesit-fold markdown))
;;
;;   ;; (setq savefold-directory (locate-user-emacs-file "savefold"))
;;   (setq savefold-directory
;;         (expand-file-name "savefold" my-shared-user-emacs-directory))
;;
;;   (setq org-startup-folded 'showeverything)
;;
;;   :preface
;;   ;; Fixes: https://github.com/jcfk/savefold.el/issues/7
;;   (defun my-savefold-utils--get-attr-table-fpath (fpath)
;;     "Return the FPATH of the attribute table file for FPATH.
;;   This naively replaces path slashes with ! (/a/b/c -> !a!b!c) leading to a
;;   chance of collision."
;;     (let* ((fpath (expand-file-name fpath))
;;            (fpath (string-replace "/" "!" fpath))
;;            (fpath (string-replace ":" "!" fpath))  ; For windows
;;            (old-fpath (expand-file-name fpath savefold-directory))
;;            (new-fpath (expand-file-name (concat fpath ".savefold")
;;                                         savefold-directory)))
;;       (if (and (file-exists-p old-fpath)
;;                (not (file-exists-p new-fpath)))
;;           old-fpath
;;         new-fpath)))
;;   (advice-add 'savefold-utils--get-attr-table-fpath :override
;;               #'my-savefold-utils--get-attr-table-fpath)
;;
;;   :config
;;   (savefold-mode 1))

;; Bug fix: https://github.com/jcfk/savefold.el/issues/7
(defun my-savefold-append-ext-advice (return-path)
  "Append `savefold' extension to the RETURN-PATH."
  (concat return-path ".savefold"))

(with-eval-after-load 'savefold
  (advice-add 'savefold-utils--get-attr-table-fpath
              :filter-return
              #'my-savefold-append-ext-advice))

(defun my-save-buffer-savefold-advice (&rest _)
  "Advise `save-buffer' to persist folds when the buffer is unmodified.
Standard save hooks handle persistence when the buffer is modified."
  (when (and (bound-and-true-p savefold-mode)
             (not (buffer-modified-p)))
    (dolist (backend (bound-and-true-p savefold-backends))
      (let ((save-func (intern-soft (format "savefold-%s--save-folds" backend)))
            (pred-func (intern-soft (format "savefold-%s--bufferp" backend))))
        (when (and save-func (fboundp save-func)
                   pred-func (fboundp pred-func)
                   (funcall pred-func))
          (funcall save-func))))))

;; (with-eval-after-load 'buffer-guardian
;;   (with-eval-after-load 'savefold
;;     (advice-add 'buffer-guardian-save-buffer :before
;;                 #'my-save-buffer-savefold-advice)
;;     (advice-add 'buffer-guardian-save-buffer-maybe :before
;;                 #'my-save-buffer-savefold-advice)))

;;; DISABLED: consult flymake

;; (with-eval-after-load 'consult
;;   (with-eval-after-load 'flymake
;;     (require 'consult-flymake)))

;; TODO fix vertico after enabling this
;; (use-package vertico-repeat
;;   ;; Vertico repeat last command
;;   :ensure nil
;;   :after vertico
;;   :commands (vertico-repeat-last
;;              vertico-repeat
;;              vertico-repeat-save)
;;   :hook
;;   (minibuffer-setup . vertico-repeat-save)
;;   :init
;;   (evil-define-key 'normal 'global (kbd "<leader>vr") #'vertico-repeat-last))

;;(use-package vertico-quick
;;  :ensure nil
;;  :after (vertico)
;;  :custom
;;  (vertico-quick1 "aoeuid")
;;  (vertico-quick2 "htns")
;;  :commands (vertico-quick-insert
;;             vertico-quick-exit
;;             vertico-quick-jump)
;;  :general
;;  (emacs-map
;;   'vertico-map
;;   "M-f" #'vertico-quick-insert
;;   "M-," #'vertico-quick-insert
;;   "M-." #'vertico-quick-exit))

;; (use-package vertico-directory
;;   :ensure nil
;;   :after vertico
;;   :defer t
;;   :commands vertico-directory-tidy
;;   ;; More convenient directory navigation commands
;;   :bind (:map vertico-map
;;               ("DEL" . vertico-directory-delete-char)
;;               ("M-DEL" . vertico-directory-delete-word))
;;   ;; Tidy shadowed file names
;;   :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;;; DISABLED: VC: Support git-crypt repositories

;; TODO use a .dir-locals.el variable fo this

;; (defun mod-better-vc-git-crypt-support ()
;;   "Make git use --textconv if the current buffer is in a git-crypt repository.
;; This function checks whether the current buffer is under Git version control and
;; whether the repository contains a .git/git-crypt directory, which indicates
;; that git-crypt is being used. If both conditions are met and --textconv is
;; not already present in `vc-git-diff-switches', it appends --textconv
;; buffer-locally. This ensures that custom diff drivers defined in
;; .gitattributes (e.g., for decrypting files) are correctly invoked during diff
;; operations."
;;   (let ((file-name (buffer-file-name (buffer-base-buffer))))
;;     (when (and (memq 'Git vc-handled-backends)
;;                (not (file-remote-p file-name))
;;                (eq (vc-backend file-name) 'Git))
;;       (let* ((top-level-dir (vc-call-backend 'Git 'root file-name)))
;;         (when (and top-level-dir
;;                    (file-directory-p (expand-file-name ".git/git-crypt"
;;                                                        top-level-dir)))
;;            (unless (member "--textconv" vc-git-diff-switches)
;;              (setq-local vc-git-diff-switches
;;                          (append vc-git-diff-switches '("--textconv")))))))))
;;
;; (add-hook 'find-file-hook #'mod-better-vc-git-crypt-support 90)

;; Prevent Emacs from closing or shrinking the *vc-diff* window after showing a
;; diff.
;;
;; By default, when you run a version control diff (e.g., with `C-x v =`), Emacs
;; will try to clean up the *vc-diff* window after the diff is done. This means
;; it might close the window or make it smaller, depending on how the diff was
;; opened.
;;
;; That behavior can be annoying if you want to keep the diff visible to review
;; it longer or if you rely on a custom window layout.
;;
;; Setting `vc-diff-finish-functions' to nil disables that automatic cleanup, so
;; the *vc-diff* window stays open and its size is left unchanged.

;; Use a concise log format that shows only the file being logged, not the full
;; repository history.
;;
;; By default, when you run `vc-print-log` (e.g., with `C-x v l`), Emacs may
;; show the full Git commit history for the entire repository, even if you're
;; only interested in changes to a specific file.
;;
;; Setting `vc-log-short-style` to '(file) tells Emacs to restrict the log to
;; just the file associated with the current buffer. This results in a much
;; shorter and more relevant log output, especially in large repositories where
;; global history is overwhelming or unnecessary.
;; (setq vc-log-short-style '(file))  ; Default: '(directory)

;; Display `vc-annotate` output using a color scale.
;; (setq vc-annotate-display-mode 'scale)

;; Limit the summary line length in Git commit messages to encourage concise
;; messages.
;; (setq vc-git-log-edit-summary-target-len 50)
;; (setq vc-git-log-edit-summary-max-len 70)

;; Configure how Emacs formats and parses Git commit logs in the VC root log
;; view. Specifies the Git log output format and a regex pattern to extract
;; commit hash, author, date, refs, and message from each line, including
;; support for --graph decorations. This enables proper display and interaction
;; with commit entries.

;; Other
;; (setq vc-git-resolve-conflicts nil)

;; Silence the vc-resolve-conflicts issue when opening a file containing
;; conflicts. Why?
;; (setq vc-resolve-conflicts nil)

;;; DISABLED: highlight-numbers

;; (use-package highlight-numbers
;;   :commands highlight-numbers-mode
;;   :hook (emacs-lisp-mode . highlight-numbers-mode))

;;; DISABLED: Font lock deferral

;; JIT Lock Defer Time
;; -------------------
;; NOTE: This adds timers, for some reason...
;; (setq jit-lock-defer-time 0.04)
;; (setq jit-lock-defer-time 0.1)
;; (setq jit-lock-defer-time 0)
;; (setq jit-lock-defer-time 0.25)

;; Override the value in dired since deleting in dired requires immediate font
;; lock update
;; (add-hook 'dired-mode-hook #'(lambda()
;;                                (setq-local jit-lock-defer-time nil)
;;                                (when (bound-and-true-p font-lock-mode)
;;                                  (font-lock-ensure))))

;; To speed up Emacs when working with large files, increasing
;; jit-lock-chunk-size to a larger value, such as 2000, will generally improve
;; performance by processing larger chunks of text at once, thereby reducing the
;; number of context-switching operations. However, be mindful of the tradeoff
;; between responsiveness and performance.
;; (setq jit-lock-chunk-size 1700)

;; The benefit of stealth fontification in Emacs, controlled by variables like
;; jit-lock-stealth-time, is that it optimizes the responsiveness of syntax
;; highlighting in large buffers by deferring font-lock updates until they are
;; absolutely necessary. This approach minimizes the impact of frequent syntax
;; re-evaluations on system performance, particularly when typing or scrolling
;; through large files. By reducing the frequency of font-lock recalculations,
;; stealth fontification ensures smoother user interactions, such as faster
;; scrolling and more immediate cursor movements, without sacrificing the
;; overall accuracy of syntax highlighting. This makes it especially beneficial
;; in large, complex files where real-time updates might otherwise cause
;; noticeable lag or slowdowns.

;; This controls the amount of time (in milliseconds) that jit-lock-mode will
;; wait before triggering a re-scan of the buffer for syntax highlighting. A
;; lower value like 16 means Emacs will update more quickly, while a higher
;; value would result in less frequent updates, possibly improving performance
;; but at the cost of delayed highlighting. jit-lock-stealth-time 16
;; (setq jit-lock-stealth-time 1)
;; jit-lock-stealth-time 0.2
;; jit-lock-stealth-time 1.0
;; jit-lock-stealth-time 2

;; This controls the priority given to jit-lock-mode when deciding whether to
;; perform syntax highlighting. Lower values (like 0.5) make jit-lock-mode more
;; "stealthy," meaning it will try to avoid interrupting the user's workflow
;; unless absolutely necessary, especially when performing other tasks.
;; (setq jit-lock-stealth-nice 0.2)

;; This enables or disables the contextual re-evaluation of font-locking. When
;; set to t, Emacs will try to do context-aware font-locking, adjusting the
;; syntax highlighting based on the context of the text, which can improve
;; highlighting accuracy for some languages.
;; (setq jit-lock-contextually t)

;; (with-no-warnings
;;   ;; Deprecated
;;   (setq jit-lock-defer-contextually jit-lock-contextually))

;; jit-lock-stealth-nice 0.1
;; jit-lock-stealth-nice 0.5

;; jit-lock-stealth-verbose nil

;; (setq jit-lock-stealth-load 10)
;; (setq jit-lock-stealth-verbose t)

;; Decrease the idle delay before context fontification happens. Setting this to
;; 0.05 (50ms) makes it nearly instantaneous without hitting performance.
;; (setq-default jit-lock-context-time 0.05)

;; Alternatively, you can completely disable deferred context fontification
;; if your machine handles syntax highlighting easily.
;; (setq jit-lock-contextually nil)

;;; DISABLED: showparen

;; BUG never turn this variable on. it will break lispy AND smartparens
;; (setq show-paren-context-when-offscreen nil)
;; (setq show-paren-ring-bell-on-mismatch nil)
;; (setq show-paren-data-function #'show-paren--default)

;;; DISABLED: hippie expand

;; (setq hippie-expand-try-functions-list '(try-expand-dabbrev
;;                                          try-expand-dabbrev-from-kill
;;                                          try-expand-dabbrev-all-buffers
;;                                          try-complete-file-name-partially
;;                                          try-complete-file-name
;;                                          try-expand-all-abbrevs
;;                                          try-expand-list
;;                                          try-expand-line
;;                                          try-complete-lisp-symbol-partially
;;                                          try-complete-lisp-symbol))

;; (setq hippie-expand-try-functions-list
;;        '(try-complete-file-name-partially
;;          try-complete-file-name
;;          try-expand-dabbrev
;;          try-expand-dabbrev-all-buffers
;;          try-expand-dabbrev-from-kill))

;;; DISABLED: TODO: Load specific local variables

;; (when (bound-and-true-p lightemacs-package-manager)
;;   (put 'lightemacs-package-manager 'safe-local-variable
;;        (lambda (val) (memq val '(use-package straight elpaca)))))

;; TODO article
;; (defun my-hack-local-variables-apply ()
;;   "Remove all file-local variables except `no-byte-compile' and `lexical-binding'.
;; They are removed from `file-local-variables-alist'. This ensures that only these
;; variables are retained, preventing unwanted local variable settings."
;;   (unless (boundp 'file-local-variables-alist)
;;     (error (concat "`file-local-variables-alist` is not bound. "
;;                    "This may indicate that file-local variables are not "
;;                    "initialized.")))
;;   (setq file-local-variables-alist
;;         (cl-remove-if-not
;;          (lambda (entry)
;;            (memq (car entry) '(no-byte-compile
;;                                lexical-binding
;;                                package-lint-batch-fail-on-warnings
;;                                byte-compile-warnings)))
;;          file-local-variables-alist)))
;; (add-hook 'before-hack-local-variables-hook #'my-hack-local-variables-apply)

;;; DISABLED: TODO bufferfile delete

;; (defun my-dired-do-delete-advice (orig-fn &rest args)
;;   "Delete current file or all marked files.
;; ORIG-FN is the advised function. ARGS are the function arguments."
;;   (interactive "P" dired-mode)
;;   (let ((marked-files (dired-get-marked-files nil (car args))))
;;     (let ((buffer (when (and marked-files
;;                              (> (length marked-files) 0))
;;                     (get-file-buffer (car marked-files)))))
;;       (if (buffer-live-p buffer)
;;           (progn
;;             (bufferfile-delete buffer)
;;             (dired-post-do-command))
;;         (apply orig-fn args)))))
;;
;; (advice-add 'dired-do-rename :around 'my-dired-do-rename-advice)

;;; DISABLED: dabbrev boundaries 1

;; dabbrev-abbrev-char-regexp: Defines WHAT you are completing. By setting this
;; to "\\sw\\|\\s_", you tell Emacs which characters belong to the string (e.g.,
;; allowing underscores and hyphens).
;;
;; By default, dabbrev frequently stops at standard word boundaries. If you have
;; a variable named get_user_data elsewhere in your file, and you type get_u and
;; press M-/, vanilla Emacs might only look at the u as the target word. It will
;; complete it to user, leaving you with the broken string get_user.
;;
;; By explicitly adding \\s_ to the regex, you instruct Emacs to treat the
;; entire programming symbol (including underscores and hyphens) as a single,
;; unbroken block. Typing get_u and pressing M-/ will correctly grab the full
;; context and expand the string to get_user_data.
;; (setq dabbrev-abbrev-char-regexp "\\sw\\|\\s_")

;;; DISABLED: dabbrev boundaries 2

;; my-cape--dabbrev-bounds: Defines WHERE the completion applies relative to
;; your cursor. By overriding this, you dictate that the completion engine must
;; never overwrite text to the right of your cursor.

;; (defun my-setup-dabbrev ()
;;   ;; Skip $ (variables)
;;   (setq-local dabbrev-abbrev-skip-leading-regexp  "\\\\$"))

;; (setq-default dabbrev-abbrev-skip-leading-regexp  "\\\\$")

;; This configuration sets `dabbrev-abbrev-skip-leading-regexp` to a regular
;; expression matching any of the characters `$`, `*`, `/`, `=`, `~`, or `'` at
;; the beginning of a word. When dabbrev expands abbreviations, it uses this
;; regexp to ignore such leading characters, preventing them from being included
;; in the expanded text. This behavior is useful in programming contexts-such as
;; Bash, Python, and YAML-where these characters often prefix identifiers or
;; tokens, ensuring that dabbrev completes only the meaningful part of the word
;; without unwanted special characters.
;; (setq dabbrev-abbrev-skip-leading-regexp "[$*/=~']")

;; (setq dabbrev-abbrev-skip-leading-regexp "\\$\\|\\*\\|/\\|=")

(defun my-cape--dabbrev-bounds ()
  "Return bounds of abbreviation using only text before point.

This variant restricts the abbreviation bounds to the symbol
fragment preceding point.  It identifies the start of the current
word (a sequence of characters matching `dabbrev-abbrev-char-regexp`)
and uses point as the end boundary.  This ensures that dabbrev
completions are based solely on the fragment already typed, not
on text following the cursor."
  (unless (boundp 'dabbrev-abbrev-char-regexp)
    (require 'dabbrev))
  (let ((re (or dabbrev-abbrev-char-regexp "\\sw\\|\\s_"))
        (limit (minibuffer-prompt-end)))
    (when (or (looking-at re)
              (and (> (point) limit)
                   (save-excursion (forward-char -1) (looking-at re))))
      (cons (save-excursion
              (while (and (> (point) limit)
                          (save-excursion (forward-char -1) (looking-at re)))
                (forward-char -1))
              (when (bound-and-true-p dabbrev-abbrev-skip-leading-regexp)
                (while (looking-at dabbrev-abbrev-skip-leading-regexp)
                  (forward-char 1)))
              (point))
            ;; This is the part that I modified
            (point)

            ;; TODO contrib to cape?
            ;;
            ;; This is the part that I removed
            ;;
            ;; The following code scans forward from point over all characters
            ;; matching re (typically word or symbol characters) to determine
            ;; the end of the current abbreviation, returning it as a point
            ;; value while leaving the cursor in place due to save-excursion;
            ;; in the original cape-dabbrev, this ensures that the completion
            ;; can replace the entire symbol under the cursor, including any
            ;; text after point, whereas fixing END to (point) restricts
            ;; completions to only the fragment typed before the cursor.
            ;;
            ;; It is not useless. it is useful because it allows cape-dabbrev
            ;; (and dabbrev-like completions) to identify the full extent of the
            ;; symbol at point, so that when a completion is chosen, it can
            ;; replace the entire word under the cursor rather than just the
            ;; part typed so far; this behavior is important in typical Emacs
            ;; completion, where completing a symbol mid-word should overwrite
            ;; the rest of the word, but if the goal is to restrict completions
            ;; to only the text before the cursor, scanning forward becomes
            ;; unnecessary and can be replaced by simply using (point) as the
            ;; end.
            ;;
            ;; (save-excursion
            ;;   (while (looking-at re)
            ;;     (forward-char 1))
            ;;   (point))
            ))))

(with-eval-after-load 'cape
  (advice-add 'cape--dabbrev-bounds :override #'my-cape--dabbrev-bounds))

;;; DISABLED: PDF tools

;; (use-package pdf-tools
;;   :defer t
;;   :commands (pdf-view-themed-minor-mode
;;              pdf-isearch-minor-mode
;;              pdf-tools-install
;;              pdf-view-mode)
;;   :functions (pdf-view-refresh-themed-buffer)
;;   :magic ("%PDF" . pdf-view-mode)
;;   :custom
;;   (pdf-view-use-scaling t)
;;   :config
;;   (pdf-tools-install :no-query)
;;   :hook
;;   ((pdf-view-mode . pdf-view-themed-minor-mode)
;;    (pdf-view-mode . pdf-isearch-minor-mode)))

;;; DISABLED: tempel

;; (use-package tempel
;;   :commands (tempel-complete
;;              tempel-insert)
;;   :bind (("S-SPC" . tempel-complete) ;; expand or insert template
;;          ("M-SPC" . tempel-insert))  ;; prompt for template
;;   ;; :init
;;   ;; Add Tempel to completion-at-point
;;   ;; (add-to-list 'completion-at-point-functions #'tempel-complete)
;;
;;   ;; Set the template file location
;;   ;; (setq tempel-path (expand-file-name "templates.eld"
;;   ;;                                     (file-name-directory load-file-name)))
;;   )
;;
;; (use-package tempel-collection
;;   :after tempel)

;;; DISABLED: vundo

;; (use-package vundo
;;   :commands vundo
;;   :bind (("C-x u" . my-vundo-open))
;;   :init
;;   (setq vundo-glyph-alist vundo-unicode-symbols
;;         vundo-compact-display t)
;;   :config
;;   (defun my-vundo-open ()
;;     "Open vundo in a non-dedicated window."
;;     (interactive)
;;     (let ((display-buffer-alist
;;            '(("\\*vundo-tree\\*"
;;               (display-buffer-in-side-window)
;;               (side . right)
;;               (window-width . 0.3)
;;               (dedicated . nil)))))
;;       (vundo))))

;;; DISABLED: Flyspell lazy

;; Unmaintained and unnecessary.

;; (use-package flyspell-lazy
;;   :commands flyspell-lazy-mode
;;   :config
;;   :hook ((after-init . flyspell-lazy-mode))
;;   :init
;;   (setq flyspell-lazy-idle-seconds 1
;;         flyspell-lazy-window-idle-seconds 3)
;;   (flyspell-lazy-mode +1))

;;; DISABLED: disproject

;; (use-package disproject
;;   :bind ( :map ctl-x-map
;;           ("p" . disproject-dispatch)
;;           :map global-map
;;           ("C-c p" . disproject-dispatch)))

;;; DISABLED: erefactor

;; (use-package erefactor
;;   :commands (erefactor-highlight-current-symbol
;;              erefactor-eval-current-defun
;;              erefactor-add-current-defun
;;              erefactor-change-prefix-in-buffer
;;              erefactor-rename-symbol-in-buffer
;;              erefactor-rename-symbol-in-package
;;              erefactor-lint-by-emacsen
;;              erefactor-lint
;;              erefactor-check-eval-mode
;;              erefactor-lazy-highlight-turn-on)
;;   :no-require t)

;; (with-eval-after-load 'erefactor
;;   (remove-hook 'emacs-lisp-mode-hook 'erefactor-lazy-highlight-turn-on)
;;   (remove-hook 'lisp-interaction-mode-hook 'erefactor-lazy-highlight-turn-on))

;;; DISABLED: dirvish

;; (use-package dirvish
;;   :ensure nil
;;   :commands dirvish-override-dired-mode)

;;; DISABLED: eldoc box

;; (use-package eldoc-box
;;   :commands (eldoc-box-hover-mode
;;              eldoc-box-help-at-point
;;              eldoc-box-quit-frame
;;              eldoc-box-reset-frame
;;              eldoc-box-scroll-up
;;              eldoc-box-scroll-down
;;              eldoc-box-hover-at-point-mode)
;;
;;   ;; :config
;;   ;; (defun rex/eldoc-box-scroll-up ()
;;   ;;   "Scroll up in `eldoc-box--frame'"
;;   ;;   (interactive)
;;   ;;   (with-current-buffer eldoc-box--buffer
;;   ;;     (with-selected-frame eldoc-box--frame
;;   ;;       (scroll-down 3))))
;;   ;; (defun rex/eldoc-box-scroll-down ()
;;   ;;   "Scroll down in `eldoc-box--frame'"
;;   ;;   (interactive)
;;   ;;   (with-current-buffer eldoc-box--buffer
;;   ;;     (with-selected-frame eldoc-box--frame
;;   ;;       (scroll-up 3))))
;;   ;; :general
;;   ;; (:keymaps 'eglot-mode-map
;;   ;;           "C-k" 'rex/eldoc-box-scroll-up
;;   ;;           "C-j" 'rex/eldoc-box-scroll-down
;;   ;;           "M-h" 'eldoc-box-eglot-help-at-point)
;;   )

;;; DISABLED: difftastic

;; (use-package difftastic
;;   :commands (difftastic-files
;;              difftastic-buffers
;;              difftastic-file-buffer
;;              ;; Other functions
;;              difftastic-rerun
;;              difftastic-dired-diff
;;              difftastic-magit-diff-buffer-file
;;              difftastic-forge-pullreq-show-diff
;;              difftastic-forge-create-pulreq-show-diff
;;              difftastic-magit-show
;;              difftastic-magit-diff
;;              difftastic-git-diff-range)
;;   :config
;;   (difftastic-bindings-mode))

;;; DISABLED: auto-highlight-symbol

;; Default: M-→/← moves to the next/previous instance of the currently
;; highlighted word
;; (use-package auto-highlight-symbol
;;   :commands (global-auto-highlight-symbol-mode
;;              auto-highlight-symbol-mode)
;;   :init
;;   (setq ahs-default-range 'ahs-range-whole-buffer)
;;   ;; (auto-highlight-symbol-mode-map (make-sparse-keymap))
;;   ;; TODO: Fix exclusions, they don't seem to work.
;;   ;; (ahs-exclude '((ruby-mode . "\_<\(end\|def\|class\|module\)\_>")))
;;
;;   (setq ahs-case-fold-search nil  ;; TODO function + same as dabbrev
;;         ahs-inhibit-face-list '(
;;                                 font-lock-comment-delimiter-face
;;                                 font-lock-comment-face
;;                                 font-lock-doc-face
;;                                 font-lock-doc-string-face
;;                                 font-lock-string-face
;;                                 tree-sitter-hl-face:comment
;;                                 tree-sitter-hl-face:doc
;;                                 tree-sitter-hl-face:string)
;;         )
;;   (setq ahs-idle-interval 0.15)
;;   (setq ahs-default-range 'ahs-range-whole-buffer)
;;
;;   ;; (bind-keys :map auto-highlight-symbol-mode-map
;;   ;;            ("M-S-<right>")
;;   ;;            ("M-S-<left>")
;;   ;;            ("M--")
;;   ;;            ("M-<left>")
;;   ;;            ("M-<right>"))
;;
;;   ;; Better?
;;   ;; (bind-keys
;;   ;;  :map auto-highlight-symbol-mode-map
;;   ;;  ("M-<"     . ahs-backward)
;;   ;;  ("M->"     . ahs-forward)
;;   ;;  ("M--"     . ahs-back-to-start)
;;   ;;  ("C-x C-'" . ahs-change-range)
;;   ;;  ("C-x C-a" . ahs-edit-mode))
;;   )

;; This breaks Org Exports; e.g.,
;; C-c C-e h o  ⇒  Match data clobbered by buffer modification hooks

;;; DISABLED: cov / underdover

;; (use-package cov
;;   :defer t
;;   :commands (cov-mode
;;              cov-clear-overlays
;;              cov-visit-coverage-file
;;              cov-set-overlays
;;              cov-update)
;;   :custom
;;   (cov-coverage-mode t)
;;   :config
;;   ;; (custom-set-faces
;;   ;;  '(cov-none-face  ((((class color)) :foreground "red")))
;;   ;;  '(cov-light-face ((((class color)) :foreground "orange")))
;;   ;;  '(cov-med-face   ((((class color)) :foreground "yellow")))
;;   ;;  '(cov-heavy-face ((((class color)) :foreground "green"))))
;;
;;   ;; (face-spec-set 'cov-none-face
;;   ;;                '((((class color)) :foreground "red")))
;;   ;;
;;   ;; (face-spec-set 'cov-light-face
;;   ;;                '((((class color)) :foreground "orange")))
;;   ;;
;;   ;; (face-spec-set 'cov-med-face
;;   ;;                '((((class color)) :foreground "yellow")))
;;   ;;
;;   ;; (face-spec-set 'cov-heavy-face
;;   ;;                '((((class color)) :foreground "green")))
;;
;;   (set-face-attribute 'cov-none-face nil :foreground "red")
;;   (set-face-attribute 'cov-light-face nil :foreground "orange")
;;   (set-face-attribute 'cov-med-face nil :foreground "yellow")
;;   (set-face-attribute 'cov-heavy-face nil :foreground "green"))

;; (use-package undercover
;;   :defer t
;;   :commands undercover)

;;; DISABLED: desktop

;; (use-package desktop
;;   :ensure nil
;;   :demand t
;;   :commands (desktop-save-mode desktop-read)
;;
;;   :preface
;;   (eval-and-compile (defvar emacs-base-dir))
;;
;;   :custom
;;   (desktop-save t)
;;   (desktop-lazy-idle-delay 1)
;;   (desktop-lazy-verbose nil)
;;   (desktop-dirname emacs-var-dir)  ;; The directory in which the desktop file should be saved.
;;   (desktop-auto-save-timeout 120)
;;   (desktop-base-lock-name ".emacs.desktop.lock")
;;   (desktop-base-file-name "emacs-desktop")
;;   (desktop-load-locked-desktop t)
;;   (desktop-missing-file-warning nil)
;;   (desktop-restore-eager t)
;;   (desktop-restore-frames t)
;;   (desktop-restore-in-current-display t)
;;   (desktop-restore-reuses-frames t)  ;; If t, restoring frames reuses existing frames.
;;   (desktop-restore-in-current-display t)  ;; NEW: is set to nil to exclude settings related to the current display
;;   (desktop-path (list (file-name-as-directory emacs-var-dir)))
;;   (desktop-files-not-to-save (concat "\\(" "\\`/[^/:]*:"
;;                                      "\\|(ftp)\\'"
;;                                      "\\|\\.asc"
;;                                      "\\|\\.gpg"
;;                                      "\\)$"))
;;
;;   :init
;;   (setf (alist-get 'background-color frameset-filter-alist) :never)
;;   (setf (alist-get 'foreground-color frameset-filter-alist) :never)
;;   (setf (alist-get 'cursor-color frameset-filter-alist) :never)
;;   (setf (alist-get 'GUI:font frameset-filter-alist) :never)
;;   (setf (alist-get 'font frameset-filter-alist) :never)
;;   (setf (alist-get 'background-mode frameset-filter-alist) :never)
;;   (setf (alist-get 'ns-appearance frameset-filter-alist) :never)
;;
;;   :config
;;   (add-to-list 'desktop-modes-not-to-save 'fundamental-mode)
;;   (add-hook 'emacs-startup-hook #'desktop-save-mode)
;;   (add-hook 'emacs-startup-hook #'desktop-read))

;;; DISABLED: projectile

;; (use-package projectile
;;   :defer t
;;   :commands (projectile-mode projectile-mode-map project-switch-project)
;;
;;   :hook
;;   (after-init . projectile-mode)
;;
;;   :preface
;;   (eval-and-compile (defvar emacs-base-dir))
;;
;;   :custom
;;   (projectile-known-projects-file (concat emacs-var-dir "projectile-auto.eld"))
;;   (projectile-auto-discover t)
;;   (projectile-enable-caching nil)
;;   ;; (projectile-enable-caching (not noninteractive))
;;   ;; (projectile-file-exists-local-cache-expire (* 5 60))
;;   ;; (projectile-file-exists-remote-cache-expire (* 10 60))
;;   (projectile-globally-ignored-file-suffixes '(".elc" ".pyc" ".o"))
;;   (projectile-globally-ignored-files '(".DS_Store" "TAGS"))
;;   (projectile-kill-buffers-filter 'kill-only-files)
;;   (projectile-project-search-path '("~/src"))
;;   (projectile-require-project-root nil)
;;   (projectile-switch-project-action #'projectile-dired)
;;   (projectile-track-known-projects-automatically t)
;;   (projectile-verbose nil)
;;   (projectile-project-root-files '(".project"
;;                                    "LICENSE"
;;                                    "COPYING"
;;                                    "README.md"
;;                                    "requirements.txt"
;;                                    "setup.py"))
;;
;;   ;; For Personal Workflow Enhancement: If your workflow benefits from seeing
;;   ;; the projects you've actively interacted with recently,
;;   ;; (projectile-sort-order 'recentf) is likely more useful. It aligns well
;;   ;; with workflows where engagement with specific files dictates project
;;   ;; relevance.
;;   ;;
;;   ;; For Active Development Focus: If you're more interested in seeing which
;;   ;; projects have changed recently, regardless of whether those changes were
;;   ;; made by you or by others (e.g., in a collaborative environment where
;;   ;; files might be updated by colleagues), then (projectile-sort-order
;;   ;; 'modification-time) might be more beneficial.
;;   ;; (projectile-sort-order 'modification-time)
;;   (projectile-sort-order 'recentf)
;;
;;   (projectile-project-root-functions
;;    '(
;;      ;; The buffer-local variable projectile-project-root.
;;      ;; Typically you'd set this variable via .dir-locals.el
;;      projectile-root-local
;;
;;      ;; Look for .projectile (projectile-dirconfig-file).
;;      projectile-root-marked
;;
;;      ;; This searches for project markers (like .git, .hg, etc.) defined in
;;      ;; projectile-project-root-files. Return the top-most (farthest from the
;;      ;; current directory) match.
;;      ;; (It's configurable via projectile-project-root-files)
;;      projectile-root-top-down
;;
;;      ;; This also searches for project markers, but it starts from your
;;      ;; current location and goes up the directory tree (think climbing the
;;      ;; tree from the top). It returns the first matching directory it finds,
;;      ;; assuming the project marker only appears once at the project's root.
;;      projectile-root-bottom-up
;;
;;      ;; Look for project markers that can appear at every level of a project
;;      ;; (e.g. Makefile or .svn) and will return the top-most match for those.
;;      projectile-root-top-down-recurring))
;;
;;   :config
;;   (add-to-list 'projectile-globally-ignored-directories emacs-base-dir)
;;
;;   (define-key projectile-mode-map (kbd "C-c p") 'projectile-command-map)
;;
;;   (with-eval-after-load 'evil
;;     ;; (evil-define-key 'normal 'global (kbd "<leader>epf") 'projectile-find-dir)
;;     ;; (evil-define-key 'normal 'global (kbd "<leader>ef") 'projectile-find-file) ;; conflict with treemacs
;;     ;; (evil-define-key 'normal 'global (kbd "<leader>ep") 'projectile-switch-project)
;;     (evil-define-key '(normal insert visual) 'global (kbd "M-p") 'projectile-switch-project))
;;
;;   (when (string= choice-minibuffer "ivy-counsel")
;;     (setq projectile-completion-system 'ivy))
;;
;;   (when my-rg-exists
;;     (setq-default projectile-generic-command my-projectile-rg-command)))

;;; Provide

(provide 'mod-misc)

;; Local variables:
;; byte-compile-warnings: (not free-vars)
;; End:

;;; mod-misc.el ends here
