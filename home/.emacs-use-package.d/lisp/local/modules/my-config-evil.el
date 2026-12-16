;;; my-config-evil.el --- My config evil -*- lexical-binding: t -*-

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

;; Config evil.

;;; Code:

;;; Require

(require 'evil)
(require 'evil-collection)
(require 'lightemacs)  ; lightemacs-save-window-start
(require 'mod-cleanup)
(require 'my-defun)
(require 'cl-lib)
(require 'seq)

;;; Load modules

(require 'sub-project)
(require 'mod-evil-smart-next-line)

;;; Wizard

;; (evil-define-key '(normal visual) my-intercept-mode-map
;;    "{" 'wizard-point-backward-to-empty-line
;;    "}" 'wizard-point-forward-to-empty-line)

(define-key evil-visual-state-map (kbd "M-j") 'wizard-move-region-down)
(define-key evil-visual-state-map (kbd "M-k") 'wizard-move-region-up)

(evil-define-key 'visual 'global (kbd "C") 'wizard-copy-unindented)

;; (use-package mod-better-grep
;;   :ensure nil
;;   :commands mod-better-grep
;;   :init
;;   (with-eval-after-load 'evil
;;     (evil-define-key 'normal 'global (kbd "<leader>gg") #'mod-better-grep)))

;; Elpaca and the built-in package
(use-package wizard
  :commands (wizard-clone-and-switch-to-indirect-buffer
             wizard-unhighlight
             wizard-toggle-highlight-at-point
             wizard-switch-to-base-buffer
             wizard-replace-symbol-at-point
             wizard-hl-todo-mode
             wizard-hl-todo-local-mode
             wizard-paste-indented
             wizard-grep
             wizard-reload-current-buffer)

  :init
  ;; (setq wizard-point-ignore-invisible t)

  ;;; Paste with current indentation
  (global-set-key (kbd "C-v") 'wizard-paste-indented)
  (evil-define-key 'insert 'global (kbd "C-v") 'wizard-paste-indented)
  (evil-define-key 'normal 'global
    (kbd "<leader>gg") 'wizard-grep
    (kbd "<leader>ll") 'wizard-reload-current-buffer)

  ;; Indirect buffer
  (evil-define-key 'normal 'global
    (kbd "<leader>ec") 'wizard-clone-and-switch-to-indirect-buffer
    (kbd "<leader>eC") 'wizard-switch-to-base-buffer)

  ;; Highlight
  ;; (evil-define-key 'normal 'global (kbd "C-h") #'wizard-toggle-highlight-at-point)
  (evil-define-key 'normal 'global
    (kbd "<leader>eh") 'wizard-toggle-highlight-at-point
    (kbd "<leader>eH") 'wizard-unhighlight)

  (add-hook-text-editing-modes 'wizard-hl-todo-local-mode)
  (add-hook 'my-scratch-buffer-created-hook 'wizard-hl-todo-local-mode)

  (with-eval-after-load 'consult
    (add-hook 'consult-preview-allowed-hooks #'wizard-hl-todo-local-mode)))

;;; Smart rename

(defun pkg-wizard-smart-rename ()
  "Smartly decide how to rename the symbol at point."
  (interactive)
  (cond
   ;; Eglot or LSP-Mode
   ((and (not (region-active-p))
         (or (bound-and-true-p eglot--managed-mode)
             (bound-and-true-p lsp-managed-mode)))
    (let* ((from-string (thing-at-point 'symbol))
           (to-string (read-string (format "Replace '%s' with: " from-string)
                                   from-string nil from-string)))
      (cond
       ((and (bound-and-true-p lsp-managed-mode)
             (fboundp 'lsp-rename))
        (lsp-rename to-string))
       ((and (bound-and-true-p eglot--managed-mode)
             (fboundp 'refactor-rename))
        (refactor-rename to-string 'eglot))
       ;; Obsolete
       ((and (bound-and-true-p eglot--managed-mode)
             (fboundp 'eglot-rename))
        (eglot-rename to-string)))))

   ;; Replace string
   (t
    (ignore-errors
      (when (fboundp 'wizard-replace-symbol-at-point)
        (wizard-replace-symbol-at-point))))))

(evil-define-key 'normal 'global (kbd "<leader>r") #'pkg-wizard-smart-rename)
(evil-define-key 'normal 'global (kbd "<leader>R") 'wizard-replace-symbol-at-point)

;;; Evil config

(setq
 evil-esc-delay 0
 ;; Suppress motion errors during keyboard macro execution in Evil
 ;;
 ;; Setting this to t prevents a keyboard macro from aborting prematurely when a
 ;; motion command fails. In standard Emacs behavior, if a macro attempts to
 ;; move past the end of a line or buffer, it immediately stops executing.
 ;; Suppressing this error allows the macro to complete its sequence, which
 ;; makes macros significantly more robust when applying repetitive edits to
 ;; text blocks or data structures with irregular line lengths.
 ;;
 ;; Tradeoff: The primary downside is the removal of a built-in safety
 ;; mechanism. Motion errors frequently act as a natural guardrail to stop
 ;; runaway macros. By ignoring these errors, a misaligned macro might continue
 ;; executing in unintended locations, resulting in corrupted text that requires
 ;; careful inspection and multiple undo operations to fix.
 evil-kbd-macro-suppress-motion-error t

 ;; Use Vim-style regular expressions in search and substitute commands,
 ;; allowing features like \v (very magic), \zs, and \ze for precise matches
 evil-ex-search-vim-style-regexp t

 ;; Do not modify the mode line to show Evil state
 evil-mode-line-format nil

 ;; Make `v$` exclude the final newline
 evil-v$-excludes-newline t

 ;; Do not move cursor back when exiting insert state
 ;;
 ;; Disabling this breaks standard Vim muscle memory. Vim always moves the cursor
 ;; one space left when exiting insert mode. Altering this behavior causes
 ;; off-by-one errors when executing normal mode commands immediately after
 ;; pressing Escape.
 evil-move-cursor-back nil

 ;; Only complete in the current buffer
 evil-complete-all-buffers nil

 evil-command-window-height 8

 evil-display-shell-error-in-message nil

 ;; Controls whether evil-collection defines Vim-unimpaired-style keybindings
 ;; (setq evil-collection-want-unimpaired-p nil)
 ;; evil-collection-want-unimpaired-p nil

 evil-collection-calendar-want-org-bindings t

 tooltip-hide-delay 20 ;; seconds
 tooltip-delay 0.3
 tooltip-short-delay 0.08

 ;; disable acceleration of scrolling
 mouse-wheel-progressive-speed nil

 inhibit-mouse-button-numbers '(1 2 3)

 ;; Do not highlight visual on all windows
 highlight-nonselected-windows nil)

(defun my-evil-visual-highlight-current-window (&optional _arg)
  "Restrict Evil visual overlays to the selected window.
_ARG is the ignored optional prefix argument from `evil-visual-highlight'."
  (unless highlight-nonselected-windows
    (let ((win (selected-window)))
      (when (overlayp evil-visual-overlay)
        (overlay-put evil-visual-overlay 'window win))
      (dolist (ov evil-visual-block-overlays)
        (overlay-put ov 'window win)))))

(advice-add 'evil-visual-highlight :after #'my-evil-visual-highlight-current-window)

;;; undo

;;; Stop Visual Paste from Overwriting Your Register

;; By default, when you highlight text in Visual mode and press p to paste, Evil
;; deletes the highlighted text and pushes it into your primary clipboard
;; register. If you try to paste that same text again, you end up pasting the
;; garbage you just deleted. Setting this variable to nil prevents visual
;; replacements from touching your yank history.
(setq evil-kill-on-visual-paste nil)

;;; Better evil

(defvar-local my-scratch-setup-done nil)

(defun my-setup-scratch-buffer ()
  "Setup the scratch buffer."
  (let ((buffer (get-buffer "*scratch*")))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (unless my-scratch-setup-done
          (setq my-scratch-setup-done t)
          (setq fill-column 60))))))

(advice-add 'scratch-buffer :after #'my-setup-scratch-buffer)

(defun evilbuffer-switch-to-scratch ()
  "Switch to the *scratch* buffer."
  (interactive)
  (scratch-buffer))

(defun evilbuffer-toggle-truncate-line ()
  "Toggle truncate line."
  (interactive)
  (let ((inhibit-message t)
        (inhibit-redisplay t))
    (if (or (bound-and-true-p visual-line-mode)
            (not truncate-lines))
        (progn
          (visual-line-mode -1)
          (toggle-truncate-lines t))
      (visual-line-mode 1)
      (toggle-truncate-lines 0))))

(defun evilbuffer-erase ()
  "Delete the entire contents of the current buffer, even if it is read-only."
  (interactive)
  (let ((buffer-name (buffer-name))
        (inhibit-read-only t))
    ;; when (yes-or-no-p "Are you sure you want to erase the buffer?")
    (erase-buffer)

    (when (equal (buffer-name) "*scratch*")
      (set-buffer-modified-p nil))

    (cond
     ((string-prefix-p "*Ollama" buffer-name)
      (cond
       ((derived-mode-p 'org-mode)
        (insert "* "))

       ((derived-mode-p 'markdown-ts-mode
                        'markdown-mode)
        (insert "# ")))

      (when (bound-and-true-p evil-local-mode)
        (evil-insert-state))))))

(defun my-clear-highlights ()
  "Clear highlight and related state in the buffer."
  (let ((inhibit-message t)
        (buffer (current-buffer)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        ;; Clear lazy highlights
        (lazy-highlight-cleanup t)

        ;; Refresh git fringe indicators (if diff-hl is used)
        (when (and (bound-and-true-p diff-hl-mode)
                   (fboundp 'diff-hl-update))
          (diff-hl-update))

        ;; Clear Evil mode highlights
        (when (fboundp 'evil-ex-nohighlight)
          (evil-ex-nohighlight))

        ;; Update font lock to clear new highlights after functions are
        ;; evaluated
        (font-lock-flush)))))

(defun evilbuffer-clear-highlights ()
  "Clear."
  (interactive)
  (save-window-excursion
    (save-excursion
      (cond
       ((string= (buffer-name) "*Messages*")
        (when (y-or-n-p "Delete the content of the *Messages* buffer?")
          (let ((inhibit-read-only t))
            (erase-buffer))))

       ;; For some reason,
       (t
        (unless (derived-mode-p 'embark-collect-mode)
          ;; Do not clear highlights during `embark-collect-mode' to prevent
          ;; disruptive color changes.
          (my-clear-highlights)))))))

(defun my-evil-disable-remove-spaces ()
  "Disable automatic removal of trailing spaces in `evil-mode'."
  (setq-local evil-maybe-remove-spaces nil))

(defun my-goto-end-of-buffer (&rest _)
  "Go to the end of the buffer."
  (interactive)
  (let ((column (current-column)))
    (unwind-protect
        (progn
          (goto-char (point-max))

          (when (and (eobp) (bolp) (not (bobp)))
            (backward-char 1))

          ;; Move backward until reaching visible text.
          ;; TODO kirigami?
          (vertical-motion 0)
          (end-of-line))
      (move-to-column column)))

  ;; (while (and (> (point) (point-min))
  ;;             (or (invisible-p (point))
  ;;                 (invisible-p (1- (point)))))
  ;;   (backward-char 1))

  ;; Move backward until reaching visible text.
  ;; Slow
  ;; (let ((invisible-fn (cond
  ;;                      ((derived-mode-p 'org-mode)
  ;;                       (lambda (position)
  ;;                         (org-invisible-p position t)))
  ;;                      ((or (derived-mode-p 'outline-mode)
  ;;                           (bound-and-true-p outline-minor-mode))
  ;;                       #'outline-invisible-p)
  ;;                      (t
  ;;                       #'invisible-p))))
  ;;   (while (and (> (point) (point-min))
  ;;               (or (funcall invisible-fn (point))
  ;;                   (funcall invisible-fn (1- (point)))))
  ;;     (backward-char 1)))

  (lightemacs-recenter-maybe -1 t))

;; TODO: Article? Bug report?
(defun my-uncomment-and-join-region ()
  "Join the selected lines."
  (interactive)
  (let* ((beg (if (use-region-p)
                  (save-excursion
                    (goto-char (region-beginning))
                    (goto-char (pos-bol))
                    (point))
                (pos-bol)))
         (end (if (use-region-p)
                  (let ((rend (region-end)))
                    (if (eq (char-before rend) ?\n)
                        (1- rend)  ; Exclude the final newline
                      rend))
                (save-excursion
                  (goto-char beg)
                  (forward-line 1)
                  (pos-eol))))
         ;; (contents (buffer-substring-no-properties beg end))
         ;; (is-comment nil)
         (original-point nil)
         (beg-line nil)
         (end-line nil))
    (save-excursion
      (when (and beg end)
        (when (> beg end)
          (let ((old-beg beg))
            (setq beg end)
            (setq end old-beg))))

      (setq original-point (if (use-region-p)
                               beg
                             (point)))

      (setq beg-line (save-excursion
                       (goto-char beg)
                       (line-number-at-pos)))
      (setq end-line (save-excursion
                       (goto-char end)
                       (line-number-at-pos)))

      ;; (unless (string= (buffer-substring-no-properties beg end)
      ;;                  contents)
      ;;   (setq is-comment t))

      (deactivate-mark)

      (when (/= beg-line end-line)
        (goto-char beg)
        (save-excursion
          (forward-line 1)
          (uncomment-region (pos-bol) end)))

      (save-excursion
        (let ((count (- end-line beg-line)))
          (goto-char beg)
          (dotimes (i count)
            (when (= (1+ i) count)
              (goto-char (pos-bol)))
            (join-line 1)))))

    (goto-char original-point)))

(evil-define-key '(normal visual) 'global (kbd "<leader>j") 'my-uncomment-and-join-region)

(defun my-bash-stdops-sre ()
  "Call sre."
  (interactive)
  (let* ((root (my-project-root-dir))
         (project-dir (when root (expand-file-name root))))
    (unless project-dir
      (user-error "Unable to find the project path: %s" project-dir))
    (when (fboundp 'bash-stdops-project-sre)
      (bash-stdops-project-sre nil nil project-dir))))

;; eval buffer
(defun evileval-buffer ()
  "Evaluate the current buffer and display a message."
  (interactive)
  (unless (derived-mode-p 'emacs-lisp-mode)
    (user-error "This function supports only emacs-lisp-mode"))
  (eval-buffer)
  ;; (when (featurep package-name)
  ;;   (unload-feature package-name t))
  ;; (load (buffer-file-name (buffer-base-buffer)))
  (message "Buffer evaluated!"))

(defun evileval-region ()
  "Evaluate the current region and display a message."
  (interactive)
  (unless (derived-mode-p 'markdown-mode
                          'markdown-ts-mode
                          'org-mode
                          'emacs-lisp-mode)
    (error "This function supports only emacs-lisp-mode"))
  (if (use-region-p)
      (progn
        (eval-region (region-beginning) (region-end))
        (message "Region evaluated!"))
    (message "No region selected!")))

(evil-define-key 'normal 'global
  (kbd "<leader>er") 'evileval-region
  (kbd "<leader>eb") 'evileval-buffer)

;; Goto end buffer
(define-key evil-normal-state-map "G" 'my-goto-end-of-buffer)

;; Enhanced versions of `evil-shift-right' and `evil-shift-left' for visual
;; mode. These functions shift the selected region to the right or left, then
;; temporarily exit normal mode to ensure the visual selection is restored
;; correctly. This provides a smoother experience when indenting multiple
;; lines in Evil visual mode, preserving the selection and allowing repeated
;; shifts without losing the highlighted region.
(defun lightemacs-evil-shift-right ()
  "Shift the selected region to the right, preserving the selection."
  (interactive)
  (when (bound-and-true-p evil-local-mode)
    (evil-shift-right evil-visual-beginning evil-visual-end 1 nil)
    (evil-normal-state)
    (evil-visual-restore)))

(defun lightemacs-evil-shift-left ()
  "Shift the selected region to the left, preserving the selection."
  (interactive)
  (when (bound-and-true-p evil-local-mode)
    (evil-shift-left evil-visual-beginning evil-visual-end 1 nil)
    (evil-normal-state)
    (evil-visual-restore)))
(evil-define-key 'visual 'global
  (kbd ">") 'lightemacs-evil-shift-right
  (kbd "<") 'lightemacs-evil-shift-left)

;; The `evil-search-next' and `evil-search-previous' functions can sometimes
;; leave the buffer window scrolled horizontally. This advice adds an around
;; advice to these functions that resets the horizontal scroll position
;; (`set-window-hscroll`) to 0 when navigating using search, so the user is
;; presented with the correct starting point for their next search.

(defun my-advice-search-next (orig-fun &rest args)
  "Advice for search-next to reset horizontal scroll position.
ORIG-FUN is the function and ARGS the arguments."
  (when (/= 0 (window-hscroll))
    (set-window-hscroll nil 0))
  (apply orig-fun args))

(defun my-advice-search-previous (orig-fun &rest args)
  "Advice for search-previous to reset horizontal scroll position.
ORIG-FUN is the function and ARGS the arguments."
  (when (/= 0 (window-hscroll))
    (set-window-hscroll nil 0))
  (apply orig-fun args))

(with-no-warnings
  (advice-add 'search-next :around #'my-advice-search-next)
  (advice-add 'search-previous :around #'my-advice-search-previous))

;; Join the current line and the next one while preserving the cursor position.
(defun evilcursor-join-normal ()
  "Join the current line and the next one while preserving the cursor position."
  (interactive)
  (save-excursion
    (evil-join (pos-bol) (pos-eol))))
(evil-define-key 'normal 'global (kbd "J") 'evilcursor-join-normal)
(evil-define-key 'visual 'global (kbd "J") 'evil-join)

;; Do not fail when the kill-ring is empty
;; To prevent the p command in Evil mode from failing when the paste ring
;; (akin to the clipboard in Vim) is empty, you can redefine the paste
;; function to check if the ring is empty before attempting to paste. Here's
;; how you can do it using Emacs Lisp:
(defun ignore-empty-ring-errors (orig-func &rest args)
  "Ignore errors related to the empty ring when calling ORIG-FUNC with ARGS."
  (condition-case nil
      (apply orig-func args)
    (error (message "Nothing to paste!") nil)))
(with-no-warnings
  (advice-add 'evil-paste-after :around #'ignore-empty-ring-errors)
  (advice-add 'evil-paste-before :around #'ignore-empty-ring-errors))

(evil-define-key '(normal insert visual) 'global (kbd "C-s")
  'buffer-guardian-save-buffer)

(defun evilclipboard-select-pasted ()
  "Visually select last pasted text."
  (interactive)
  (evil-goto-mark ?\[)
  (evil-visual-char)
  (evil-goto-mark ?\]))
(with-no-warnings
  (define-key evil-normal-state-map (kbd "gp") 'evilclipboard-select-pasted)
  (define-key evil-normal-state-map (kbd "<leader>gp") 'evilclipboard-select-pasted))

(evil-set-leader 'normal (kbd ","))
(evil-set-leader 'visual (kbd ","))
(with-eval-after-load 'ibuffer
  (evil-define-key 'normal ibuffer-mode-map (kbd ",") nil))

(with-eval-after-load 'eldoc
  (eldoc-add-command-completions "evilcursor-"))

(evil-define-key 'normal 'global
  (kbd "<leader>q") #'ibuffer
  (kbd "<leader>sre") 'my-bash-stdops-sre
  (kbd "<leader>ev") 'tab-bar-switch-to-tab)

;; Buggy
;; (evil-define-key '(visual normal insert) 'global (kbd "M-p") 'my-project-switch-project)

(evil-define-key 'insert 'global
  (kbd "M-H") 'evil-backward-word-begin
  (kbd "M-L") 'evil-forward-word-begin)

(with-eval-after-load 'icomplete
  (evil-define-key 'normal icomplete-fido-mode-map
    (kbd "j") 'icomplete-forward-completions
    (kbd "k") 'icomplete-backward-completions
    (kbd "<down>") 'icomplete-forward-completions
    (kbd "<up>") 'icomplete-backward-completions)
  (evil-define-key 'insert icomplete-fido-mode-map
    (kbd "M-j") 'icomplete-forward-completions
    (kbd "M-k") 'icomplete-backward-completions))

(with-eval-after-load 'eat
  ;; Causes problems
  ;; (evil-define-key 'insert eat-mode-map (kbd "C-c")
  ;;   #'eat-self-input)
  (evil-define-key 'insert eat-mode-map
    (kbd "M-<left>") 'eat-self-input
    (kbd "M-<right>") 'eat-self-input
    (kbd "M-j") 'eat-self-input
    (kbd "M-k") 'eat-self-input
    (kbd "M-H") 'eat-self-input
    (kbd "M-L") 'eat-self-input))

(with-eval-after-load 'dired
  (evil-define-key 'normal dired-mode-map (kbd "~") 'my-dired-home))

(evil-define-key 'normal 'global
  (kbd "<leader>im") 'inhibit-mouse-mode
  (kbd "<leader>ib") #'ibuffer)
  ;;; Automatic removal of spaces
(add-hook 'evil-insert-state-entry-hook #'my-evil-disable-remove-spaces)

(define-key evil-normal-state-map (kbd "C-l") 'evilbuffer-clear-highlights)
(define-key evil-insert-state-map (kbd "C-l") 'evilbuffer-clear-highlights)
(define-key evil-visual-state-map (kbd "C-l") 'evilbuffer-clear-highlights)
(with-eval-after-load 'messages-buffer-mode
  (define-key messages-buffer-mode-map (kbd "C-l") 'evilbuffer-clear-highlights))

(define-key evil-normal-state-map (kbd "<leader>wr") 'evilbuffer-toggle-truncate-line)
(define-key evil-normal-state-map (kbd "<leader>eB") 'evilbuffer-erase)

;; TODO patch evil: this should restore point with :restore-point t
(with-no-warnings
  (evil-define-operator my-evil-fill-and-move-operator (beg end)
    "Fill text and move point to the end of the filled region BEG and END.
This enhancement prevents the cursor from moving."
    :move-point nil
    :type line
    :restore-point t
    (let ((inhibit-redisplay t))
      (save-excursion
        (evil-fill-and-move beg end)))))
(define-key evil-normal-state-map "gq" 'my-evil-fill-and-move-operator)

;; It seems to only work when declared as default

(dolist (mode '(vterm-mode
                eat-mode
                ;; eshell-mode
                term-mode))
  (add-to-list 'evil-emacs-state-modes mode))

(when (daemonp)
  (global-set-key (kbd "C-x C-c") 'my-save-buffers-kill-emacs))

(define-key evil-normal-state-map (kbd "C-q") 'my-save-buffers-kill-emacs)

;; Make goto mark use ' to restore the column
(define-key evil-motion-state-map "`" 'evil-goto-mark-line)
(define-key evil-motion-state-map "'" 'evil-goto-mark)

;; Useful to insert a quote instead of two quotes when packages such as electric quote are activated
(define-key evil-insert-state-map (kbd "C-\"") (lambda () (interactive) (insert "\"")))

(global-set-key (kbd "M-c") nil)  ;; Change the word to uppercase in Emacs
(global-set-key (kbd "M-v") nil)  ;; scroll the buffer up by one screenful
(global-set-key (kbd "M-z") nil)  ;; Zap to char (delete text from the current cursor position up to a specific character)

(define-key evil-insert-state-map (kbd "C-a") nil)
(define-key evil-insert-state-map (kbd "A-DEL") 'evil-delete-backward-word)
(define-key evil-insert-state-map (kbd "C-<Backspace>") 'evil-delete-backward-word)
;; (define-key evil-normal-state-map (kbd "gdp") 'delete-pair)  ;; NOTE: broken
(define-key evil-normal-state-map (kbd "<leader>p") 'delete-pair)
(define-key evil-normal-state-map (kbd "<leader>k") 'describe-key)
(define-key evil-insert-state-map (kbd "C-e") 'move-end-of-line)
(define-key evil-insert-state-map (kbd "C-b") 'move-beginning-of-line)


(define-key evil-visual-state-map (kbd "u") 'ignore) ;; Disable lower/upper case region
(define-key evil-visual-state-map (kbd "U") 'ignore) ;; Disable lower/upper case region
(define-key evil-visual-state-map (kbd "C-c") 'evil-yank)

;; (define-key evil-normal-state-map (kbd "<leader>gs") 'global-text-scale-adjust)

;; (define-key evil-normal-state-map (kbd "<leader>t")  'tab-bar-duplicate-tab)
(define-key evil-normal-state-map (kbd "<leader>t")  'tab-new)

(define-key evil-normal-state-map (kbd "<leader>T")  'tab-bar-change-tab-group)
(define-key evil-normal-state-map (kbd "<leader>em") 'toggle-menu-bar-mode-from-frame)

(with-eval-after-load 'tmpedit
  (define-key evil-normal-state-map (kbd "<leader>cf") 'tmpedit-file)
  (define-key evil-normal-state-map (kbd "<leader>cE") 'tmpedit-diff)
  (define-key evil-normal-state-map (kbd "<leader>ce") 'tmpedit-ediff-clipboard))

(defun my-go-home ()
  "Go home."
  (interactive)
  (if (fboundp 'my-wip)
      (my-wip)
    (find-file "~/")))
(define-key evil-normal-state-map (kbd "<leader>ww") 'my-go-home)
(define-key evil-normal-state-map (kbd "<leader>W")  'my-go-home)

(evil-define-key 'normal 'global (kbd "<leader>gs") #'evilbuffer-switch-to-scratch)

;; (when (fboundp 'my-dabbrev-completion-backwards)
;;   (setq evil-complete-next-func #'my-dabbrev-completion-backwards))
;;
;; (when (fboundp 'my-dabbrev-completion-forward)
;;   (setq evil-complete-previous-func #'my-dabbrev-completion-forward))
;; TODO use cape-dabbrev
;; (define-key evil-insert-state-map (kbd "C-p") 'my-dabbrev-completion-backwards)
;; (define-key evil-insert-state-map (kbd "C-n") 'my-dabbrev-completion-forward)

(defun my-dabbrev-completion-forward-all-buffers (arg)
  "Advice around `dabbrev-completion', with the same ARG arguments."
  (let ((dabbrev-check-all-buffers t))
    (dabbrev-completion arg)))

(with-eval-after-load 'vertico
  ;; Conflict with markdown-mode
  ;; (evil-define-key '(insert normal) 'global (kbd "S-<return>") 'embark-dwim)
  (evil-define-key '(insert normal) vertico-map
    (kbd "C-f") 'vertico-scroll-up
    (kbd "C-b") 'vertico-scroll-down)
  (evil-define-key 'normal vertico-map
    (kbd "gg") 'vertico-first
    (kbd "G") 'vertico-last
    (kbd "<escape>") nil)
  (evil-define-key 'insert vertico-map
    (kbd "<tab>") 'vertico-insert
    (kbd "M-k") 'vertico-previous
    (kbd "M-j") 'vertico-next)

  ;; Useful for vertico-buffer
  (evil-define-key 'normal vertico-map
    (kbd "M-k") 'vertico-previous
    (kbd "M-j") 'vertico-next)

  ;; I do not like it
  ;; (define-key minibuffer-local-map (kbd "<up>") 'previous-history-element)
  ;; (define-key minibuffer-local-map (kbd "<down>") 'next-history-element)
  (define-key minibuffer-local-map (kbd "C-<up>") 'previous-history-element)
  (define-key minibuffer-local-map (kbd "C-<down>") 'next-history-element)

  ;; Open in a NEW TAB
  (evil-define-key 'normal vertico-map (kbd "<leader>t") #'my-tab-new-embark-dwim)

  (if (< emacs-major-version 31)
      (lightemacs-module-load '(le-wgrep))
    (push 'wgrep-mode mod-cleanup-packages-list))
  ;; (require 'le-wgrep)

  (defun my-grep-edit ()
    "Enable any available grep edit mode."
    (interactive)
    ;; wgrep (always, because grep-change-to-grep-edit-mode doesn't work)
    (if (< emacs-major-version 31)
        (when (fboundp 'wgrep-change-to-wgrep-mode)
          (wgrep-change-to-wgrep-mode)
          (when (fboundp 'wgrep-finish-edit)
            ;; TODO: save and restore the cursor: wgrep-finish-edit
            (evil-define-key 'normal 'local (kbd "C-s")
              (lambda()
                (interactive)
                (lightemacs-save-window-scroll
                  (lightemacs-save-window-start
                    (save-mark-and-excursion
                      (wgrep-finish-edit)
                      (wgrep-change-to-wgrep-mode))))))))
      ;; Emacs >= 31
      (when (fboundp 'grep-change-to-grep-edit-mode)
        (grep-change-to-grep-edit-mode)
        (when (fboundp 'grep-edit-save-changes)
          ;; TODO: save and restore the cursor: wgrep-finish-edit
          (evil-define-key 'normal 'local (kbd "C-s")
            (lambda()
              (interactive)
              (grep-edit-save-changes)))))))

  ;; (add-hook 'embark-after-export-hook #'my-grep-edit)

  (evil-define-key 'normal 'global
    (kbd "<leader>ed") 'embark-dwim
    (kbd "<leader>ea") 'embark-act))

(with-eval-after-load 'vterm
  (evil-define-key 'insert vterm-mode-map
    (kbd "M-H") 'my-vterm--send-Alt-Shift-H
    (kbd "M-L") 'my-vterm--send-Alt-Shift-L)

  (define-key vterm-mode-map (kbd "C-c C-c") 'vterm--self-insert)

  (define-key vterm-mode-map (kbd "M-j") 'vterm--self-insert)
  (define-key vterm-mode-map (kbd "M-k") 'vterm--self-insert)
  (evil-define-key 'insert vterm-mode-map
    (kbd "M-j") 'vterm--self-insert
    (kbd "M-k") 'vterm--self-insert)

  ;; Tell vterm to pass C-g directly to the underlying shell

  ;; This is an "Emacs vs. Terminal" clash. It happens because Emacs and
  ;; the shell (like bash or zsh) have completely different ideas about what
  ;; C-g is supposed to do.
  ;;
  ;; In Emacs, C-g is the universal "cancel/abort" shortcut (keyboard-quit). To
  ;; play nicely with Emacs, vterm intercepts C-g by default so you can still
  ;; use it to cancel Emacs commands.
  ;;
  ;; Because vterm intercepts it, the C-g keypress is never actually sent to
  ;; your shell.
  ;;
  ;; If you press C-g to try and cancel a terminal command, the shell doesn't
  ;; receive anything. Worse, if your shell is in a mode that is actively
  ;; waiting for a C-g to cancel out of a specific state (like a C-r reverse
  ;; history search), it stays permanently stuck in that state. Your keystrokes
  ;; start doing weird things because the shell is still searching, making it
  ;; look like the terminal is completely frozen or broken.
  ;; (define-key vterm-mode-map (kbd "C-g") 'vterm--self-insert)
  (define-key vterm-mode-map (kbd "M-H") 'my-vterm--send-Alt-Shift-H)
  (define-key vterm-mode-map (kbd "M-L") 'my-vterm--send-Alt-Shift-L))

;;; eglot

;; (define-key evil-normal-state-map (kbd "<leader>ef") 'my-eglot-format-buffer)

;;; evil jump

(defun eviljump-goto-definition-recenter (&optional force-all)
  "Find definition and recenter the window.
When FORCE-ALL is non-nil, use all functions."
  (interactive)
  (let ((old-buffer (current-buffer))
        (previous-point (point))
        (previous-point-marker (point-marker))
        (inhibit-redisplay t)
        (inhibit-message t)
        ;; TODO patch
        ;; Load history makes Emacs load from history in priority (~/.emacs.d
        ;; instead of your buffer-local load-path)
        ;; (load-history nil)
        )
    (evil-goto-definition)

    ;; When already on the definition, `evil-goto-definition' still moves
    ;; point to the beginning of the definition; restore point to keep the
    ;; original column when neither the buffer nor the line changed.
    (when (and (eq old-buffer (current-buffer))
               (= (line-number-at-pos previous-point) (line-number-at-pos)))
      (goto-char previous-point))

    ;; mod-recenter-after-jump.el does this
    ;; (when (and (or (not (eq old-buffer (current-buffer)))
    ;;                (and
    ;;                 (not (pos-visible-in-window-p (point) (selected-window) t))
    ;;                 (/= previous-point (point)))))
    ;;   (recenter (/ (window-body-height) 4)))
    ))

(evil-define-key 'normal 'global
  (kbd "gd") 'eviljump-goto-definition-recenter
  (kbd "<leader>d") 'eviljump-goto-definition-recenter
  (kbd "<leader>D") 'eviljump-goto-definition-recenter)

;;; evilwindow: split and select

(defun evilwindow-split-and-select-new-window (split-direction)
  "Split the window in the specified direction then switch to the new window.
SPLIT-DIRECTION is the direction (v or h).
By using this function, Emacs and Evil can mimic the behavior of Vim when the
user presses Ctrl-w v and Ctrl-w s. It prohibits Emacs from altering the cursor
position when the user presses Ctrl-v or Ctrl-s to create a new split and
guarantees that the new window is selected, as in Vim."
  ;; Save current buffer's cursor position and view
  (let ((buf (current-buffer))
        (pos (point))
        (view (window-start)))
    ;; Split the window
    (if (string= split-direction "v")
        (evil-window-vsplit)
      (evil-window-split))
    ;; Restore cursor and view of previous window
    (with-current-buffer buf
      (goto-char pos)
      (set-window-start nil view t))
    ;; Go back to the previous window
    ;; (other-window 1)
    ))

(defun evilwindow-split-select-below ()
  "Split the window horizontally then switch to the new window."
  (interactive)
  (evilwindow-split-and-select-new-window "h"))

(defun evilwindow-split-select-right ()
  "Split the window vertically then switch to the new window."
  (interactive)
  (evilwindow-split-and-select-new-window "v"))

(defun evilwindow-edit-fold-and-open-first-fold (file-path)
  "Edit, fold, and open the first fold of FILE-PATH."
  (when (and (fboundp 'kirigami-close-folds)
             (fboundp 'kirigami-open-fold))
    (let ((file-buffer (find-buffer-visiting file-path)))
      (if file-buffer
          (switch-to-buffer file-buffer)
        (find-file file-path)
        (kirigami-close-folds)
        (kirigami-open-fold)
        (evil-goto-line 1)))))

(define-key evil-normal-state-map (kbd "C-w v") 'evilwindow-split-select-right)
(define-key evil-normal-state-map (kbd "C-w s") 'evilwindow-split-select-below)

;;; evil: browse-url

(defun my-evil-browse-url-copy-to-clipboard (url &optional _args)
  "Copy the URL to the clipboard instead of opening it."
  (dolist (register '(?\" ?*))
    (evil-set-register register url))
  (message "URL copied to clipboard: %s" url))

;; Override the browse-url function
(setq browse-url-browser-function 'my-evil-browse-url-copy-to-clipboard)

;;; evil consult

;; (defun my-consult-fd-project ()
;;   "Run `consult-fd' in the root directory of the current project."
;;   (interactive)
;;   (require 'consult)
;;   (let* ((project (project-current nil "."))
;;          (project-root (when (and project
;;                                   (fboundp 'project-root))
;;                          (project-root project)))
;;          (consult-fd-args
;;           (when (boundp 'consult-fd-args)
;;             (concat consult-fd-args
;;                     " --threads "
;;                     (number-to-string (num-processors))))))
;;     (if (fboundp 'consult-fd)
;;         (consult-fd project-root)
;;       (error "Undefined: consult-fd"))))

(defun my-consult-fd-project ()
  "Run `consult-fd' in the root directory of the current project."
  (interactive)
  (require 'consult)
  (let* ((project (project-current))
         (root (if project
                   (project-root project)
                 default-directory))
         (consult-fd-args (if (boundp 'consult-fd-args)
                              (concat consult-fd-args
                                      " --threads "
                                      (number-to-string (num-processors)))
                            consult-fd-args)))
    (if (fboundp 'consult-fd)
        (consult-fd root)
      (user-error "Consult-fd is not available"))))

(defun my-consult-project-files ()
  "Select a file from all files in the current project.
Gathers files using `project-files' and prompts via `consult--read'."
  (interactive)
  (require 'consult)
  (if (fboundp 'consult--read)
      (progn
        (require 'project)
        (let* ((project (project-current t))
               (root (if project (project-root project) default-directory))
               (files (when project (project-files project))))
          (if files
              (let* ((relative-files (mapcar
                                      (lambda (f)
                                        (file-relative-name f root))
                                      files))
                     (selected (consult--read
                                relative-files
                                :prompt "Project file: "
                                :sort t
                                :category 'file)))
                (when selected
                  (find-file (expand-file-name selected root))))
            (user-error "No active project or files found"))))
    (error "Undefined: `consult--read'")))

(defun my-consult-imenu ()
  "Call `consult-imenu'."
  (interactive)
  ;; (transient-mark-mode -1)
  ;; (when (fboundp 'evil-normal-state)
  ;;    (evil-normal-state))
  (if (fboundp 'consult-imenu)
      (consult-imenu)
    (error "Undefined: consult-imenu")))

(define-key evil-normal-state-map (kbd "<leader>ff") 'my-consult-imenu)

(define-key evil-normal-state-map (kbd "<leader>B") 'consult-buffer)
;; (define-key evil-normal-state-map (kbd "<leader>b") 'consult-recent-file)

(defun my-consult-buffer ()
  "My consult buffer."
  (interactive)
  (when (fboundp 'consult-buffer)
    (let ((orig-buffer-list (symbol-function 'buffer-list)))
      (cl-letf (((symbol-function 'buffer-list)
                 (lambda (&optional frame)
                   (seq-remove (lambda (buf)
                                 (provided-mode-derived-p
                                  (buffer-local-value 'major-mode buf)
                                  'dired-mode))
                               (funcall orig-buffer-list frame)))))
        (consult-buffer)))))

(define-key evil-normal-state-map (kbd "<leader>m") 'consult-project-buffer)
(define-key evil-normal-state-map (kbd "M-/") 'consult-line)

(define-key evil-normal-state-map (kbd "C-p") 'my-consult-fd-project)

(defun my-consult-grep-dir (&optional dir)
  "Execute ripgrep in the current directory, using the selection if available.
DIR is the directory."
  (interactive)
  (require 'consult)
  (progn
    (let ((selection (when (use-region-p)
                       (buffer-substring-no-properties (region-beginning)
                                                       (region-end))))
          (consult-ripgrep-args (when consult-ripgrep-args
                                  (concat consult-ripgrep-args
                                          " --threads "
                                          (number-to-string (num-processors))))))
      (when selection
        (save-excursion
          (deactivate-mark)))

      (my-save-all-buffers)
      (when (fboundp 'consult-ripgrep)
        (consult-ripgrep (or dir (buffer-cwd)) selection)))))

(defun my-consult-grep-project ()
  "Run `consult-fd` in the root directory of the current project."
  (interactive)
  (require 'consult)
  (let* ((project (project-current nil "."))
         (project-root (when (and project (fboundp 'project-root))
                         (project-root project))))
    (my-consult-grep-dir (or project-root (buffer-cwd)))))

;; (evil-define-key 'normal 'global (kbd "gR") 'my-consult-grep-project)
;; (evil-define-key 'normal 'global (kbd "gR") 'my-consult-grep-dir)

(evil-define-key 'normal 'global
  (kbd "<leader>gR") 'my-consult-grep-dir
  (kbd "<leader>gr") 'my-consult-grep-project)

;;; evil org

(defun my-evil-delete-to-heading-star ()
  "Delete everything before the cursor except the first '*' and space.

In Org mode with Evil insert state, this function deletes everything before the
cursor except the first Org heading star (`*`), the space following it, and any
word after the space that contains at least two uppercase characters."
  (interactive)
  (let ((cur-point (point)))
    (save-excursion
      (if (re-search-backward
           "^\\(*+\\)\\( +\\)\\([A-Z]\\{2,\\}\\)?\\( +\\)?"
           (pos-bol) t)
          (let ((delete-start (match-end 0)))
            (delete-region delete-start cur-point))
        (evil-delete-back-to-indentation)))))

(with-eval-after-load 'org
  (evil-set-initial-state 'org-agenda-mode 'motion)
  (evil-set-initial-state 'org-agenda-mode 'normal)

  (evil-define-key 'motion org-agenda-keymap (kbd "/") 'org-agenda-filter)
  (evil-define-key 'normal org-agenda-keymap
    (kbd "<leader>cd") 'org-agenda-todo
    (kbd "<tab>") 'org-agenda-set-tags)
  (evil-define-key '(normal motion) org-agenda-keymap
    (kbd "<leader>oo") 'org-agenda-set-tags
    ;; (kbd "<tab>") 'org-agenda-goto
    (kbd "C-l")
    (lambda()
      (interactive)
      (when (fboundp 'org-agenda-filter-remove-all)
        (org-agenda-filter-remove-all))

      (evilbuffer-clear-highlights)))

  (evil-define-key 'insert org-mode-map (kbd "C-u") 'my-evil-delete-to-heading-star)

  (evil-define-key 'normal org-mode-map
    (kbd "<leader>oo") 'org-set-tags-command
    (kbd "<leader>xx") 'org-babel-execute-maybe
    (kbd "<leader>cd") 'my-org-toggle-todo))

(evil-define-key 'normal 'global
  (kbd "<leader>oa") 'org-agenda
  (kbd "<leader>ol") 'org-agenda-list
  (kbd "<leader>oc") 'org-capture
  (kbd "<leader>od") 'org-deadline
  (kbd "<leader>os") 'org-schedule
  (kbd "<leader>Z") 'my-org-agenda-switch-to-todos)

;;; Equivalent to Vim's Ctrl-p and Ctrl-n

;; Rank Cape Dabbrev candidates by their occurrence positions because its
;; default candidate order does not represent distance from point. The normal
;; command searches both directions; the backward command prioritizes preceding
;; occurrences, then wraps from the buffer end. Candidates absent from the
;; accessible source buffer follow local matches.
;;
;; Markers track the completion region as text changes and exclude it from the
;; searches. Sorting metadata is attached directly to the completion table so
;; Corfu applies it during both initial and subsequent updates. This metadata
;; takes precedence over corfu-history-mode's default sorter when
;; corfu-sort-override-function is nil.

(defun my-dabbrev-sort-by-distance (beg end candidates &optional backward)
  "Sort CANDIDATES by distance from point.
BEG and END are markers delimiting the active completion region.
Exclude that region and match complete symbols in the accessible
source buffer.

When BACKWARD is nil, rank by the nearest occurrence in either
direction.  Otherwise, rank preceding occurrences first, nearest
first, then wrap from the end of the accessible buffer.

Keep candidates absent from the buffer last in their original order."
  (let ((buffer (marker-buffer beg)))
    (if (not (and (buffer-live-p buffer)
                  (eq buffer (marker-buffer end))))
        candidates
      (with-current-buffer buffer
        (save-excursion
          (save-match-data
            (let* ((origin (point))
                   (case-fold-search
                    (if (eq dabbrev-case-fold-search 'case-fold-search)
                        case-fold-search
                      dabbrev-case-fold-search))
                   (ranked
                    (mapcar
                     (lambda (candidate)
                       (let ((regexp
                              (concat (if (string-match-p "\\`\\(?:\\sw\\|\\s_\\)" candidate) "\\_<" "")
                                      (regexp-quote candidate)
                                      (if (string-match-p "\\(?:\\sw\\|\\s_\\)\\'" candidate) "\\_>" "")))
                             (distance most-positive-fixnum))
                         (goto-char beg)
                         (when (re-search-backward regexp nil t)
                           (setq distance
                                 (- origin (match-beginning 0))))
                         (if backward
                             (when (= distance most-positive-fixnum)
                               (goto-char (point-max))
                               (when (re-search-backward regexp end t)
                                 (setq distance
                                       (+ (- origin (point-min))
                                          (- (point-max)
                                             (match-beginning 0))))))
                           (goto-char end)
                           (when (re-search-forward regexp nil t)
                             (setq distance
                                   (min distance
                                        (- (match-beginning 0) origin)))))
                         (cons distance candidate)))
                     candidates)))
              (mapcar #'cdr
                      (cl-stable-sort ranked #'< :key #'car)))))))))

(defun my-dabbrev-sort-by-backward-distance (beg end candidates)
  "Sort CANDIDATES by backward distance, excluding BEG through END.
Rank preceding occurrences first, then wrap from the buffer end."
  (my-dabbrev-sort-by-distance beg end candidates t))

(defun my-dabbrev-completion-table (table sorter string predicate action)
  "Delegate completion to TABLE with SORTER in its metadata.
Pass STRING, PREDICATE and ACTION through to TABLE."
  (if (eq action 'metadata)
      `(metadata
        (display-sort-function . ,sorter)
        (cycle-sort-function . ,sorter)
        ,@(cdr (completion-metadata string table predicate)))
    (complete-with-action action table string predicate)))

(defun my-cape-dabbrev-capf (&optional sort-function)
  "Return Cape Dabbrev completions ordered by symbol proximity.
Return nil when no abbreviation precedes point.
SORT-FUNCTION defaults to `my-dabbrev-sort-by-distance' and receives
the completion region's beginning marker, end marker and candidates."
  (if (fboundp 'cape-dabbrev)
      (when (and (> (point) (if (minibufferp)
                                (minibuffer-prompt-end)
                              (point-min)))
                 (save-excursion
                   (backward-char 1)
                   (looking-at-p
                    (or dabbrev-abbrev-char-regexp "\\sw\\|\\s_\\|[$@%#]"))))
        (let ((result (cape-dabbrev)))
          (when result
            (let* ((beg (copy-marker (nth 0 result)))
                   (end (copy-marker (nth 1 result) t))
                   (sorter
                    (apply-partially
                     (or sort-function #'my-dabbrev-sort-by-distance)
                     beg end))
                   (table
                    (apply-partially #'my-dabbrev-completion-table
                                     (nth 2 result) sorter)))
              (append (list beg end table)
                      (list :display-sort-function sorter
                            :cycle-sort-function sorter)
                      (nthcdr 3 result))))))
    (user-error "Undefined: cape-dabbrev")))

(defun my-cape-dabbrev-backward-capf ()
  "Return Cape Dabbrev completions ordered by backward distance."
  (my-cape-dabbrev-capf #'my-dabbrev-sort-by-backward-distance))

(defun my-cape-dabbrev-backward ()
  "Complete with preceding symbols first, nearest first.
Wrap from the buffer end after preceding occurrences.
Candidates absent from the accessible source buffer follow."
  (interactive)
  (require 'cape)
  (require 'dabbrev)
  (if (fboundp 'cape-interactive)
      (cape-interactive #'my-cape-dabbrev-backward-capf)
    (user-error "Undefined: cape-interactive")))

(defun my-cape-dabbrev-forward ()
  "Complete with nearby symbols first, searching both directions.
Candidates absent from the accessible source buffer follow."
  (interactive)
  (require 'cape)
  (require 'dabbrev)
  (if (fboundp 'cape-interactive)
      (cape-interactive #'my-cape-dabbrev-capf)
    (user-error "Undefined: cape-interactive")))

(with-eval-after-load 'corfu
  (setq corfu-sort-override-function nil))

(evil-define-key 'insert 'global
  (kbd "C-p") 'my-cape-dabbrev-backward
  (kbd "C-n") 'my-cape-dabbrev-forward)

;;; cape: evil

;; TODO lightemacs?
(defun my-minibuffer-setup-dabbrev-evil ()
  "Bind `C-p' and `C-n' to dabbrev completion in minibuffer using evil."
  (evil-define-key 'insert 'local
    (kbd "C-p") 'cape-dabbrev
    (kbd "C-n") 'cape-dabbrev))
(add-hook 'minibuffer-setup-hook #'my-minibuffer-setup-dabbrev-evil)

(with-eval-after-load 'cape
  (evil-define-key 'insert 'global (kbd "C-x C-f") 'cape-file))

(with-eval-after-load 'cape
  ;; Emulate Vim's C-x C-f

  ;; Use symbol occurence to sort candidates
  ;;
  ;; To achieve this, you must rely on the natural search order of dabbrev
  ;; (which scans from the cursor outwards) and prevent corfu from re-sorting
  ;; the candidates. By default, corfu sorts candidates by length or
  ;; alphabetically, which overrides the proximity-based order returned by the
  ;; backend.
  ;;
  ;; You can use cape-capf-properties to strictly disable sorting for
  ;; cape-dabbrev while keeping the default sorting for other backends.
  (if (fboundp 'cape-capf-properties)
      (add-to-list 'completion-at-point-functions
                   (cape-capf-properties 'cape-dabbrev :sort nil))
    (error "Undeclared: cape-capf-properties")))

;;; evil corfu

;; TODO lightemacs?
(evil-define-key 'insert 'global (kbd "C-x C-f") 'cape-file)

(with-eval-after-load 'corfu
  (evil-define-key 'insert 'global (kbd "C-SPC") 'completion-at-point)

  (unless (display-graphic-p)
    (define-key key-translation-map (kbd "C-@") (kbd "C-SPC"))))

;;; evil inferior mode (Python)

(defun evilinferior-run-python ()
  "Run Python."
  (interactive)
  (run-python)
  (let* ((python-buffer-name "*Python*")
         (python-buffer (get-buffer python-buffer-name)))
    (when python-buffer
      (switch-to-buffer python-buffer)
      (with-current-buffer python-buffer
        (evil-insert 1)))))

(defun evilinferior-mode-clear ()
  "Equivalent to clear the screen in a terminal."
  (interactive)
  ;; (evil-insert-state)
  (recenter 0))

(defun evilinferior-setup ()
  "Set up keybinding for recentering in inferior modes."
  ;; (evil-define-key 'normal 'local (kbd "M-k") 'comint-previous-input)
  ;; (evil-define-key 'normal 'local (kbd "M-j") 'comint-next-input)
  (evil-define-key '(normal insert) 'local (kbd "C-l") 'evilinferior-mode-clear))

;; Python
(add-hook 'inferior-python-mode-hook 'evilinferior-setup)
(add-hook 'ielm-mode-hook 'evilinferior-setup)

;; M-DEL and C-<backspace> in Emacs modify the kill ring. The following
;; makes both key mappings use the Evil version that does not modify the
;; kill ring.
(global-set-key (kbd "C-<backspace>") #'evil-delete-backward-word)
(global-set-key (kbd "M-DEL") #'evil-delete-backward-word)

(evil-define-key 'normal 'global
  (kbd "<leader>ep") 'evilinferior-run-python
  (kbd "<leader>el") 'ielm)

;;; check parens no jump

;; TODO: Part of smooth cursor?
;;-----------------------------
(defun my-check-parens-no-jump (&optional no-error)
  "Check for unbalanced parentheses in the current buffer.
This function scans the entire buffer for balanced parentheses.  If an imbalance
is found, it either triggers a user error or simply shows a message, depending
on the optional argument NO-ERROR.
If NO-ERROR is non-nil, it only displays a message about the unmatched
parenthesis or quote, including the line number, column, and file name, but does
not raise an error.
If NO-ERROR is nil or omitted, a user error is raised with the same details, and
the function returns nil.
If the parentheses are balanced, the function returns t."
  (interactive)
  (condition-case data
      (progn
        (scan-sexps (point-min) (point-max))
        ;; Return t
        t)
    (scan-error
     (let* ((char (nth 2 data))
            (msg
             (format "Unmatched bracket or quote in line %s, column %s in %s"
                     (line-number-at-pos char)
                     (let ((column (save-excursion (goto-char char)
                                                   (current-column))))
                       (when (integerp column)
                         (1+ column)))
                     (let ((file-name (buffer-file-name (buffer-base-buffer))))
                       (when file-name
                         (abbreviate-file-name file-name))))))

       (if no-error
           (message msg)
         (user-error msg))
       ;; Return nil
       nil))))

;; Use va( instead
(defun my-elisp-mode-select-sexp ()
  "Select the sexp at point."
  (interactive)
  (let ((bounds (bounds-of-thing-at-point 'sexp)))
    (if bounds
        (progn
          (goto-char (car bounds))
          (push-mark (point) t t)
          (goto-char (cdr bounds))
          (activate-mark))
      (message "No sexp at point."))))

;; apheleia does this
(with-eval-after-load 'lisp
  (advice-add 'check-parens :override #'my-check-parens-no-jump))

(add-hook 'emacs-lisp-mode-hook
          (lambda ()
            (evil-define-key 'normal 'global (kbd "gV")
              #'my-elisp-mode-select-sexp)

            (add-hook 'evil-insert-state-exit-hook
                      (lambda() (when (and
                                       (fboundp 'evil-insert-state-p)
                                       (evil-insert-state-p))
                                  (my-check-parens-no-jump t)))
                      nil t)
            (add-hook 'after-save-hook #'my-check-parens-no-jump -99 t)))

;;; Markdown mode

(defun my-markdown-dwim ()
  "Context-sensitive handler for C-c C-c in `markdown-mode'.
If point is inside a code block, call `markdown-edit-code-block'.
If point is inside a table, call `markdown-table-align'.
Otherwise, fallback to `markdown-do'."
  (interactive)
  (cond
   ((and (fboundp 'markdown-code-block-at-point-p)
         (fboundp 'markdown-edit-code-block)
         (markdown-code-block-at-point-p))
    (markdown-edit-code-block))
   ((and (fboundp 'markdown-table-at-point-p)
         (fboundp 'markdown-table-align)
         (markdown-table-at-point-p))
    (markdown-table-align))
   ((fboundp 'markdown-do)
    (markdown-do))))

(with-eval-after-load 'markdown-mode
  ;; Disable markdown-do, which checks/unchecks list items: - [x]
  (evil-define-key 'normal markdown-mode-map
    (kbd "<return>") nil
    (kbd "RET") nil
    (kbd "C-c C-c") 'my-markdown-dwim))

;;; Code that replaces evil visualstar

(defun le-evil--search-regexp (regex direction count)
  "Search for REGEX.
Inspired from `evil-ex-start-word-search'.
The search matches the COUNT occurrence of the word.  The DIRECTION argument
should be either `forward' or `backward', determining the search direction."
  (setq evil-ex-search-count count
        evil-ex-search-direction direction
        evil-ex-search-pattern
        (let (evil-ex-search-vim-style-regexp)
          (evil-ex-make-search-pattern regex))
        evil-ex-search-offset nil
        evil-ex-last-was-search t)
  ;; Update search history unless this pattern equals the previous pattern
  (unless (equal regex (car evil-ex-search-history))
    (push regex evil-ex-search-history))
  (evil-push-search-history regex (eq direction 'forward))
  (evil-ex-delete-hl 'evil-ex-search)
  (evil-ex-search-next count))

(defun evilbuffer-search-symbol (&optional direction)
  "Search for the symbol at point using Evil search.
The DIRECTION argument can be either \='forward' or \='backward, determining the
search direction (default: \='forward)."
  (interactive)
  (let* ((visual-p (evil-visual-state-p))
         (count 1)
         (direction (or direction 'forward))
         (bounds (unless visual-p
                   (bounds-of-thing-at-point 'symbol)))
         ;; Fetch boundaries before evil-exit-visual-state deactivates the region
         (bnd-start (if visual-p
                        (region-beginning)
                      (car bounds)))
         (bnd-end (if visual-p
                      (region-end)
                    (cdr bounds)))
         (text (if visual-p
                   (let ((selection (buffer-substring-no-properties
                                     bnd-start
                                     bnd-end)))
                     (evil-exit-visual-state)
                     selection)
                 (thing-at-point 'symbol t)))
         (current-pattern (and evil-ex-search-pattern
                               (car evil-ex-search-pattern)))
         (regex (when text
                  (if visual-p
                      (regexp-quote text)
                    (concat "\\_<" (regexp-quote text) "\\_>")))))
    (when regex
      (if (and current-pattern
               (string= regex current-pattern))
          ;; Instead of calling `le-evil--search-regexp' for the same keyword,
          ;; just highlight the current keyword
          (condition-case err
              (progn
                ;; Both `save-window-excursion' and `save-excursion' are used
                ;; here to ensure that performing the search does not move the
                ;; cursor or change the visible portion of the buffer
                ;; (`window-start'). This allows Evil's search functions to
                ;; update highlights and internal search state while leaving the
                ;; user's point and window view completely unchanged.
                (save-window-excursion
                  (save-excursion
                    ;; Use evil-ex-search-next instead of the interactive evil-ex-search
                    (evil-ex-search-next count))))
            (search-failed
             nil))
        ;; Both `save-window-excursion' and `save-excursion' are used here to
        ;; ensure that performing the search does not move the cursor or change
        ;; the visible portion of the buffer (`window-start'). This allows
        ;; Evil's search functions to update highlights and internal search
        ;; state while leaving the user's point and window view completely
        ;; unchanged.
        (save-window-excursion
          (save-excursion
            ;; Search from the beginning or from the end
            (if (eq direction 'forward)
                (goto-char (point-min))
              (goto-char (point-max)))

            (le-evil--search-regexp regex
                                    direction
                                    count))))

      ;; When `le-evil--search-regexp' executes, Evil updates
      ;; `evil-ex-search-match-beg' and `evil-ex-search-match-end' to the
      ;; distant location it just found. You have to manually overwrite those
      ;; internal variables with your original coordinates so the highlight
      ;; applies to the text currently under your point.
      (when (and bnd-start bnd-end)
        (setq evil-ex-search-match-beg bnd-start
              evil-ex-search-match-end bnd-end)
        (when (boundp 'evil-ex-search-pattern)
          (evil-ex-search-activate-highlight evil-ex-search-pattern))))))

(defun le-evil--search-symbol-backwards ()
  "Search for the symbol at point using Evil search.
The DIRECTION argument can be either `forward' or `backward', determining the
search direction (default: \='forward)."
  (interactive)
  (evilbuffer-search-symbol 'backward))

;; Key mappings
(define-key evil-normal-state-map (kbd "*") 'evilbuffer-search-symbol)
(define-key evil-visual-state-map (kbd "*") 'evilbuffer-search-symbol)
(define-key evil-normal-state-map (kbd "#") 'le-evil--search-symbol-backwards)
(define-key evil-visual-state-map (kbd "#") 'le-evil--search-symbol-backwards)
(define-key evil-visual-state-map (kbd "?") 'le-evil--search-symbol-backwards)

;;; vterm settings

;; VTERM ESCAPE TO EVIL-NORMAL STATE
;;
;; By default, vterm intercepts the Escape (ESC) key and sends it straight to
;; the underlying terminal shell.
;;
;; This code changes that behavior: pressing ESC inside a vterm buffer will now
;; instantly exit Evil "Insert State" and put you into Evil "Normal State" (Vim
;; command mode). This allows you to easily scroll back through terminal
;; history, search, and copy text using standard Vim motions.
(defun my-evil-collection-vterm-toggle-send-escape ()
  "Enable vterm toggle send escape."
  ;; With the first line, you can use a binding like M-SPC ESC (M-SPC being the
  ;; default alt-leader key) to switch the vterm buffer to evil normal state.
  ;; Most of the time I don't use it, and simply interact with the vterm the
  ;; same exact way I do with any other terminal.
  (when (and (not (bound-and-true-p evil-collection-vterm-send-escape-to-vterm-p))
             (fboundp 'evil-collection-vterm-toggle-send-escape))
    (let ((inhibit-message t))
      (evil-collection-vterm-toggle-send-escape))))

(add-hook 'vterm-mode-hook #'my-evil-collection-vterm-toggle-send-escape)

;; Disables inverse video rendering in vterm.
;; This fixes the issue where the underlying shell visually highlights
;; pasted text with a white background due to bracketed paste mode.
(defun my-vterm--send-Alt-Shift-H ()
  "Send Alt Shift H to vterm."
  (interactive)
  (when (fboundp 'vterm-send-key)
    (vterm-send-key (kbd "H") t t)))

(defun my-vterm--send-Alt-Shift-L ()
  "Send Alt Shift L to vterm."
  (interactive)
  (when (fboundp 'vterm-send-key)
    (vterm-send-key (kbd "L") t t)))

(defun my-vterm-insert-at-prompt ()
  "Move the Emacs point to the terminal cursor and enter Evil insert state."
  (interactive)
  (when (fboundp 'vterm-reset-cursor-point)
    (vterm-reset-cursor-point)
    (when (bound-and-true-p evil-local-mode)
      (evil-insert-state))))

(defun my-vterm-direct-paste ()
  "Send the clipboard contents directly to the vterm process."
  (interactive)
  ;; (when (fboundp 'vterm-yank)
  ;;    (let ((inhibit-message t))
  ;;      (vterm-yank)
  ;;      (deactivate-mark)))

  (when (fboundp 'vterm-send-string)
    (let* ((text (current-kill 0 t))
           (clean-text (substring-no-properties text)))
      (vterm-send-string clean-text))))

;; Evil state mappings for smooth transitions
;; Doesn't work
;; (with-eval-after-load 'vterm
;;   (define-key vterm-mode-map (kbd "C-a p") #'vterm-yank))

(with-eval-after-load 'vterm
  ;; Map common insert keys to jump to the prompt first
  (evil-define-key 'normal vterm-mode-map
    "i" 'my-vterm-insert-at-prompt
    "a" 'my-vterm-insert-at-prompt
    "I" 'my-vterm-insert-at-prompt
    "A" 'my-vterm-insert-at-prompt)

  ;; (define-key vterm-mode-map (kbd "C-a") nil)
  ;; TODO fix
  ;; (let ((insert-map (evil-get-auxiliary-keymap vterm-mode-map 'insert t)))
  ;;   ;; (keymap-unset insert-map "C-a" t)
  ;;   (define-key insert-map (kbd "C-a p") #'my-vterm-direct-paste))

  ;; Bind C-y to paste in vterm insert mode
  (evil-define-key 'insert vterm-mode-map
    (kbd "C-y") 'my-vterm-direct-paste
    ;; TODO fix
    ;; (kbd "C-a p") 'my-vterm-direct-paste
    ;; Alternatively, bind C-S-v to paste in vterm insert mode
    (kbd "C-S-v") 'my-vterm-direct-paste
    ;; Return to insert mode easily
    ;; Ensure C-g works to return to normal mode from insert mode
    ;; Escape to normal state using C-c <escape> or C-c [
    (kbd "C-c <escape>") 'evil-normal-state
    (kbd "C-c [") 'evil-normal-state))

;;; Silence C-f

(evil-define-command evilcursor-scroll-page-down (count)
  "Scroll the window COUNT pages downwards.
This prevents `evil-scroll-page-down' from displaying: End of buffer."
  :repeat nil
  :keep-visual t
  (interactive "p")
  (ignore-errors (evil-scroll-page-down count)))

(evil-define-key 'motion 'global (kbd "C-f") #'evilcursor-scroll-page-down)

;;; Backward char

(evil-define-motion evilcursor-backward-char (count &optional crosslines noerror)
  "Move cursor to the left by COUNT characters.
Movement is restricted to the current line unless CROSSLINES is non-nil.
If NOERROR is non-nil, don't signal an error upon reaching the beginning
of the line or the buffer; just return nil."
  :type exclusive
  (interactive "<c>" (list evil-cross-lines
                           (evil-kbd-macro-suppress-motion-error)))
  (ignore-errors (evil-backward-char count crosslines noerror)))

(evil-define-motion evilcursor-forward-char (count &optional crosslines noerror)
  "Move cursor to the right by COUNT characters.
Movement is restricted to the current line unless CROSSLINES is non-nil.
If NOERROR is non-nil, don't signal an error upon reaching the end
of the line or the buffer; just return nil."
  :type exclusive
  (interactive "<c>" (list evil-cross-lines
                           (evil-kbd-macro-suppress-motion-error)))
  (ignore-errors (evil-forward-char count crosslines noerror)))

(evil-define-key 'motion 'global
  (kbd "l") #'evilcursor-forward-char
  (kbd "h") #'evilcursor-backward-char)

;;; Evil search next and previous

(evil-define-motion evilcursor-find-char (count char)
  "Move to the next COUNT'th occurrence of CHAR."
  :type inclusive
  (interactive "<c><C>")
  (let ((evil-respect-visual-line-mode nil))
    (evil-find-char count char)))

(evil-define-motion evilcursor-find-char-backward (count char)
  "Move to the previous COUNT'th occurrence of CHAR."
  :type exclusive
  (interactive "<c><C>")
  (let ((evil-respect-visual-line-mode nil))
    (evil-find-char-backward count char)))

(evil-define-motion evilcursor-find-char-to (count char)
  "Move before the next COUNT'th occurrence of CHAR."
  :type inclusive
  (interactive "<c><C>")
  (let ((evil-respect-visual-line-mode nil))
    (evil-find-char-to count char)))

(evil-define-motion evilcursor-find-char-to-backward (count char)
  "Move before the previous COUNT'th occurrence of CHAR."
  :type exclusive
  (interactive "<c><C>")
  (let ((evil-respect-visual-line-mode nil))
    (evil-find-char-to (- (or count 1)) char)))

(define-key evil-motion-state-map "t" 'evilcursor-find-char-to)
(define-key evil-motion-state-map "T" 'evilcursor-find-char-to-backward)
(define-key evil-motion-state-map "f" 'evilcursor-find-char)
(define-key evil-motion-state-map "F" 'evilcursor-find-char-backward)

;;; Global keys

;; In insert mode, clicking on the end of line moves the cursor to the end of
;; line then back the to the character before the end of line
;; TODO patch
(setq evil-move-beyond-eol t)

(evil-define-motion my-evil-end-of-line (count)
  "Move the cursor to the end of the current line.
Never go beyond EOL.
If COUNT is given, move COUNT - 1 lines downward first."
  :type inclusive
  (let ((evil-move-beyond-eol t))
    (evil-end-of-line count)
    ;; This prevents `evil-end-of-line' from setting `most-positive-fixnum' to
    ;; the temporary column
    (setq-local temporary-goal-column (current-column))))

(define-key evil-motion-state-map "$" 'my-evil-end-of-line)
(define-key evil-motion-state-map [end] 'my-evil-end-of-line)

;;; Toggle comment

(defun le--toggle-comment-region (beg end)
  "Toggle comments between BEG and END.
In `outline-mode', `org-mode', or `outline-minor-mode', unfold the region first."
  ;; (cond
  ;;  ((derived-mode-p 'org-mode)
  ;;   (if (fboundp 'org-fold-region)
  ;;       (org-fold-region beg end nil)
  ;;     (outline-flag-region beg end nil)))
  ;;  ((or (derived-mode-p 'outline-mode)
  ;;       (bound-and-true-p outline-minor-mode))
  ;;   (outline-flag-region beg end nil)))
  (comment-or-uncomment-region beg end))

(evil-define-operator le-evil-toggle-comment-visual (beg end)
  "Toggle comment from BEG to END."
  :move-point nil
  :restore-point t
  (interactive "<r>")
  (le--toggle-comment-region beg end))

(defun le-evil-toggle-comment-line ()
  "Toggle comment in the current line."
  (interactive)
  (le--toggle-comment-region (pos-bol) (pos-eol)))

;; (defun le-evil-toggle-comment-line ()
;;   "Toggle comment in the current line."
;;   (interactive)
;;   (le--toggle-comment-region (pos-bol) (pos-eol)))

(define-key evil-normal-state-map (kbd "gC") #'le-evil-toggle-comment-line)
(define-key evil-normal-state-map (kbd "gc") #'le-evil-toggle-comment-visual)
(define-key evil-visual-state-map (kbd "gc") #'le-evil-toggle-comment-visual)

;;; Package: quick-sdcv

(defun my-setup-quick-sdcv ()
  "Setup quick-sdcv."
  ;; (goto-address-mode 1)
  (wizard-hide-truncation-and-continuation-indicators)

  ;; (let ((inhibit-message t))
  ;;   (visual-line-mode 1)
  ;;   ;; (toggle-truncate-lines 0)
  ;;   )
  )

(add-hook 'quick-sdcv-mode-hook 'my-setup-quick-sdcv)
(add-hook 'quick-sdcv-mode-hook 'goto-address-mode)

(setq quick-sdcv-fold-on-search t)

(define-key evil-normal-state-map (kbd "<leader>sd") 'quick-sdcv-search-input)

;; (setq quick-sdcv-dictionary-prefix-symbol "{U+25BA}")

;; Dictionary lookup
(dolist (mode-hook '(markdown-mode-hook
                     markdown-ts-mode-hook
                     org-mode-hook
                     txt-file-mode-hook))
  (add-hook mode-hook
            (lambda ()
              (setq-local evil-lookup-func 'quick-sdcv-search-at-point))))

;;; quick-fasd

(defun my-find-file ()
  "Find a file.."
  (interactive)
  (cond
   ;; ((and (project-current)
   ;;       (fboundp 'my-consult-project-files))
   ;;  (my-consult-project-files))

   (t
    (if (fboundp 'consult-recent-file)
        (consult-recent-file)
      (error "Undefined: `consult-recent-file'"))
    ;; (quick-fasd-find-file)
    )))

(with-eval-after-load 'le-quick-fasd
  (define-key evil-normal-state-map (kbd "<leader>b") 'my-find-file)
  (evil-define-key 'normal 'global (kbd "<leader>fd") 'quick-fasd-find-directory))

;;; DISABLED: Reduce messages

;; (defun lightemacs-evil--suppress-evil-search-error (orig-fn &rest args)
;;   "Handle `search-failed' errors from Evil search commands.
;; ORIG-FN is the original Evil function being advised.
;; ARGS is the list of arguments passed to ORIG-FN."
;;   (if lightemacs-evil-suppress-search-failed
;;       (condition-case err
;;           (apply orig-fn args)
;;         (search-failed
;;          (when executing-kbd-macro
;;            ;; Propagate the error so keyboard macros abort properly
;;            (signal (car err) (cdr err)))))
;;     (apply orig-fn args)))
;;
;; (when lightemacs-evil-suppress-search-failed
;;   (with-eval-after-load 'evil-commands
;;     (advice-add 'evil-ex-search-next :around #'lightemacs-evil--suppress-evil-search-error)
;;     (advice-add 'evil-ex-search-previous :around #'lightemacs-evil--suppress-evil-search-error)))

;;; Use-package pathaction

(defun pathaction-install ()
  "Install."
  (interactive)
  (when (fboundp 'pathaction-run)
    (pathaction-run "install")))

(defun pathaction-main ()
  "Execute main the task."
  (interactive)
  (when (fboundp 'pathaction-run)
    (pathaction-run "main")))

(define-key evil-normal-state-map (kbd "<leader>ee") #'pathaction-main)
(define-key evil-normal-state-map (kbd "<leader>ei") #'pathaction-install)
(define-key evil-normal-state-map (kbd "<leader>xx") #'pathaction-main)

(with-eval-after-load 'pathaction
  (remove-hook 'pathaction-before-run-hook 'save-some-buffers)
  (remove-hook 'pathaction-before-run-hook 'pathaction--save-buffer)
  (add-hook 'pathaction-before-run-hook #'my-save-all-buffers))

(defun my-setup-ultisnips-mode ()
  "Setup `ultisnips-mode'."
  (setq stripspace-normalize-indentation nil))
(add-hook 'ultisnips-mode-hook #'my-setup-ultisnips-mode)

;;; Compilation: pathaction

;; This isn't good because pathaction can be interactive.

;; (defun my-compilation-pathaction-install ()
;;   "Compile current file using pathaction install."
;;   (interactive)
;;   (let ((target-file (or buffer-file-name
;;                          (buffer-file-name (buffer-base-buffer)))))
;;     (when target-file
;;       (let ((quoted-file (shell-quote-argument target-file)))
;;         (compile (format "pathaction -t install %s" quoted-file))))))
;;
;; (defun my-compilation-pathaction-main ()
;;   "Compile current file using pathaction main."
;;   (interactive)
;;   (let ((target-file (or buffer-file-name
;;                          (buffer-file-name (buffer-base-buffer)))))
;;     (when target-file
;;       (let ((quoted-file (shell-quote-argument target-file)))
;;         (compile (format "pathaction -t main %s" quoted-file))))))
;;
;; (define-key evil-normal-state-map (kbd "<leader>ee") #'my-compilation-pathaction-main)
;; (define-key evil-normal-state-map (kbd "<leader>ei") #'my-compilation-pathaction-install)

;;; Better vc

(defun mod-better-vc-diff ()
  "Save and call `vc-diff' silently."
  (interactive)
  (let ((inhibit-message t))
    (my-save-all-buffers)
    (vc-diff)))

(defun mod-better-vc-git-toplevel ()
  "Opens the directory returned by `git rev-parse --show-toplevel`."
  (interactive)
  (let ((git-toplevel (vc-root-dir)))
    (cond
     ((and git-toplevel (file-directory-p git-toplevel))
      (find-file git-toplevel)
      (user-error "Git top-level directory not found"))

     (t
      (user-error "Not a Git repository")))))

;; (evil-define-key 'normal 'global (kbd "<leader>vl") #'better-vc-version-diff-main)
;; (evil-define-key 'normal 'global (kbd "<leader>vd") #'vc-print-log)
(define-key evil-normal-state-map (kbd "<leader>gt") #'mod-better-vc-git-toplevel)
(define-key evil-normal-state-map (kbd "<leader>vt") #'mod-better-vc-git-toplevel)
(define-key evil-normal-state-map (kbd "<leader>vd") #'mod-better-vc-diff)

(global-set-key (kbd "C-x ve") 'vc-ediff)

;; TODO: Not available in emacs 31
;; (define-key evil-normal-state-map (kbd "<leader>vb") #'vc-print-branch-log)


;;; Scroll the window down

(evil-define-command my-evil-scroll-line-down (count)
  "Scroll the window COUNT lines downward.
The key distinction from the main option is that this variant preserves the
column layout, except when a point falls on the first visible line."
  :repeat nil
  :keep-visual t
  (interactive "p")
  ;; TODO pull request evil mode
  (scroll-up count))

(with-no-warnings
  (define-key evil-normal-state-map (kbd "C-e") #'my-evil-scroll-line-down))

;;; M-e/M-y: Scroll line up and down

(evil-define-command evilcursor-scroll-line-up (count)
  "Scroll the window COUNT lines upwards and move the cursor COUNT downwards."
  :repeat nil
  :keep-visual t
  (interactive "p")
  (let (scroll-preserve-screen-position)
    (evil-scroll-line-down count)
    (evil-next-line count)))

(evil-define-command evilcursor-scroll-line-down (count)
  "Scroll the window COUNT lines downwards and move the cursor COUNT upwards."
  :repeat nil
  :keep-visual t
  (interactive "p")
  (let (scroll-preserve-screen-position)
    (evil-scroll-line-up count)
    (evil-previous-line count)))

(define-key evil-normal-state-map (kbd "M-e") 'evilcursor-scroll-line-up)
(define-key evil-normal-state-map (kbd "M-y") 'evilcursor-scroll-line-down)

;;; bufferfile

(evil-define-key 'normal 'global
  (kbd "<leader>ur") 'bufferfile-rename
  (kbd "<leader>ud") 'bufferfile-delete)

;;; lightemacs-dired-filter-toggle

(with-eval-after-load 'dired
  (lightemacs-module-load '(le-dired-filter))

  (evil-define-key 'normal dired-mode-map (kbd "I")
    'lightemacs-dired-filter-global-toggle))

;;; flyspell

(defun my-flyspell-region (beg end)
  "Flyspell the region from BEG to END."
  (interactive "r")
  (flyspell-region beg end)
  (message "Flyspell region done"))

(defun my-flyspell-buffer ()
  "Flyspell the whole buffer.
In `prog-mode', this configures flyspell to check only comments and strings."
  (interactive)
  (save-excursion
    (when (derived-mode-p 'prog-mode)
      (setq flyspell-generic-check-word-predicate
            'flyspell-generic-progmode-verify))
    (flyspell-buffer))
  (message "Flyspell buffer done"))

(defun my-flyspell-clear ()
  "Clear all Flyspell overlays from the current buffer."
  (interactive)
  (when (fboundp 'flyspell-delete-all-overlays)
    (flyspell-delete-all-overlays)))

(evil-define-key 'visual 'global (kbd "<leader>fs") #'my-flyspell-region)
(evil-define-key 'normal 'global
  (kbd "<leader>fb") #'my-flyspell-buffer
  (kbd "<leader>fc") #'my-flyspell-clear)

;;; Do not display Search Failed in evil-ex
(defun my-around-evil-ex-search-update-pattern-no-echo (fn &rest args)
  "FN is the advised function.  ARGS are the function arguments."
  (cl-letf (((symbol-function #'evil-ex-echo)
             (lambda (&rest _args) nil)))
    ;; Fixes:
    ;; - Debugger entered--Lisp error: (wrong-type-argument window-live-p nil)
    ;; - #<subr select-window>(nil norecord)
    ;; - apply(#<subr select-window> (nil norecord))
    ;; - select-window(nil norecord)
    ;; - #<subr evil-ex-search-update-pattern>()
    ;; - my-around-evil-ex-search-update-pattern-no-echo(#<subr
    ;;   evil-ex-search-update-pattern>)
    (when (minibuffer-selected-window)
      (apply fn args))))

(with-eval-after-load 'evil-search
  (when (fboundp 'my-around-evil-ex-search-update-pattern-no-echo)
    (advice-add 'evil-ex-search-update-pattern
                :around #'my-around-evil-ex-search-update-pattern-no-echo)))

;;; term setup

(with-eval-after-load 'term
  ;; Allows C-s to reach the terminal (e.g., for shell history search) instead
  ;; of triggering Emacs isearch, and prevents Evil from overriding this
  ;; behavior.
  (define-key term-raw-map (kbd "C-s") 'term-send-raw)
  (evil-define-key 'insert term-raw-map (kbd "C-s") nil)) ;; unbind isearch

(evil-define-key 'insert term-raw-map
  (kbd "C-V") 'term-paste
  ;; Forwards Alt/Meta navigation keys to the terminal process. Using vector
  ;; notation prevents Emacs from interpreting Meta as an ESC prefix, which
  ;; avoids "ESC ESC" delay/clashes.
  (kbd "M-H") 'term-send-raw-meta
  (kbd "M-J") 'term-send-raw-meta
  (kbd "M-K") 'term-send-raw-meta
  (kbd "M-L") 'term-send-raw-meta

  (kbd "M-h") 'term-send-raw-meta
  (kbd "M-j") 'term-send-raw-meta
  (kbd "M-k") 'term-send-raw-meta
  (kbd "M-l") 'term-send-raw-meta)

(defun my-ansi-term-send-escape ()
  "Send a literal ASCII escape character to the terminal.
This bypasses Emacs's event system to prevent wrong-type-argument errors
and ensures TUI apps like Vim receive an immediate exit signal."
  (interactive)
  (let ((proc (get-buffer-process (current-buffer))))
    (when proc (process-send-string proc "\e"))))

(with-eval-after-load 'term
  ;; Ensures the physical Escape key sends the raw character code to the
  ;; subprocess rather than being intercepted by Emacs's global map.
  ;;
  ;; Fixes: (wrong-type-argument characterp escape) when term-send-raw-meta is
  ;; used as a function instead of my-ansi-term-send-escape
  (define-key term-raw-map (kbd "<escape>") 'my-ansi-term-send-escape))

;; Forces Evil to pass Escape to the terminal in both Insert and Normal states.
;; This allows you to use Vim-inside-Emacs without Evil-inside-Emacs
;; intercepting the key first.
;; Fixes: (wrong-type-argument characterp escape) when term-send-raw-meta is
;; used as a function instead of my-ansi-term-send-escape
(evil-define-key '(insert normal) term-raw-map (kbd "<escape>")
  'my-ansi-term-send-escape)

(defun my-term-setup ()
  "Configuration for term and `ansi-term' buffers."
  ;; Bind C-c to return to normal mode, since Escape is now consumed by the
  ;; terminal Since Escape is now sent to the terminal, this provides an
  ;; alternative chord to escape the Emacs-Evil state itself.
  (evil-local-set-key 'insert (kbd "C-c ESC") #'evil-normal-state)
  (evil-local-set-key 'insert (kbd "C-c <escape>") #'evil-normal-state))

(add-hook 'term-mode-hook #'my-term-setup t)

;;; Evil outline

(with-eval-after-load 'outline
  (require 'my-evil-outline))

;;; Highlight search after paste

;; TODO: Send patch to evil?

(defun my-evil-refresh-search-highlight (&rest _)
  "Refresh Evil search overlays after buffer changes.
Accepts any arguments so it can be used as advice or a hook."
  (when (and (eq evil-search-module 'evil-search)
             (evil-ex-hl-active-p 'evil-ex-search)
             (boundp 'evil-ex-search-pattern)
             evil-ex-search-pattern)
    (evil-ex-search-activate-highlight evil-ex-search-pattern)))

;; Evil paste commands
(advice-add 'evil-paste-after :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-paste-before :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-visual-paste :after #'my-evil-refresh-search-highlight)

;; Evil undo and redo commands
(advice-add 'evil-undo :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-redo :after #'my-evil-refresh-search-highlight)

;; Evil mode text transformations and macros
(advice-add 'evil-join :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-replace :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-ex-substitute :after #'my-evil-refresh-search-highlight)
(advice-add 'evil-execute-macro :after #'my-evil-refresh-search-highlight)

;; Org-mode structural movements and visibility
(with-eval-after-load 'org
  (advice-add 'org-metaleft :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-metaright :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-shiftmetaleft :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-shiftmetaright :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-sort :after #'my-evil-refresh-search-highlight)

  ;; Org-mode table manipulation
  (advice-add 'org-table-move-row-down :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-table-move-row-up :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-table-move-column-left :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-table-move-column-right :after #'my-evil-refresh-search-highlight)

  (advice-add 'org-metaup :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-metadown :after #'my-evil-refresh-search-highlight)

  (advice-add 'org-move-subtree-up :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-move-subtree-down :after #'my-evil-refresh-search-highlight)

  (advice-add 'org-move-item-up :after #'my-evil-refresh-search-highlight)
  (advice-add 'org-move-item-down :after #'my-evil-refresh-search-highlight)
  ;; It is also highly recommended to refresh after toggling visibility
  ;; (advice-add 'org-cycle :after #'my-evil-refresh-search-highlight)
  ;; (advice-add 'org-shifttab :after #'my-evil-refresh-search-highlight)
  )

;; Outline-mode and outline-minor-mode structural movements
(with-eval-after-load 'outline
  (advice-add 'outline-move-subtree-up :after #'my-evil-refresh-search-highlight)
  (advice-add 'outline-move-subtree-down :after #'my-evil-refresh-search-highlight))

;;; Copy the whole buffer

(defun my-copy-whole-buffer-evil ()
  "Copy the entire buffer without moving the cursor and sync with Evil registers."
  (interactive)
  (save-excursion
    (let ((text (buffer-substring-no-properties (point-min) (point-max))))
      ;; Copy to the standard Emacs kill-ring / system clipboard
      (kill-new text)
      ;; Force sync with Evil's yank register (0) and default register (")
      (when (fboundp 'evil-set-register)
        (evil-set-register ?\" text)
        (evil-set-register ?0 text))))
  (message "Buffer copied."))

;; Example binding to C-c b c
;; (global-set-key (kbd "C-c b c") 'my-copy-whole-buffer-evil)
(evil-define-key 'normal 'global (kbd "<leader>cb") #'my-copy-whole-buffer-evil)

;;; Paste and fill

(defun my-evil-paste-and-fill ()
  "Paste text after point and fill the pasted region."
  (interactive)
  (atomic-change-group
    (call-interactively #'evil-paste-after)
    (fill-region (evil-get-marker ?\[) (evil-get-marker ?\]))))

(defun my-evil-paste-before-and-fill ()
  "Paste text before point and fill the pasted region."
  (interactive)
  (atomic-change-group
    (call-interactively #'evil-paste-before)
    (fill-region (evil-get-marker ?\[) (evil-get-marker ?\]))))

(define-key evil-normal-state-map (kbd "<leader>fp") #'my-evil-paste-and-fill)
(define-key evil-normal-state-map (kbd "<leader>fP") #'my-evil-paste-before-and-fill)

;;; Disable emacs state

;; The key combination C-z (Control-z) is bound to toggle the editor into
;; evil-emacs-state. Entering Emacs state temporarily suspends normal Vim
;; bindings, causing standard Emacs keybindings to take over until C-z is
;; pressed again.
;;
;; The following disables this behavior and prevent accidental state switching,
;; unbind C-z in the relevant Evil maps. Add the following Emacs Lisp code to
;; the configuration file (e.g., init.el or .emacs):
(define-key evil-insert-state-map (kbd "C-z") #'ignore)
(define-key evil-motion-state-map (kbd "C-z") #'ignore)

;; (setq evil-toggle-key "")

;;; Intercept

(defun my-shell-pop ()
  "Close the minibuffer if active, then launch `shell-pop'."
  (interactive)
  ;; (let ((process-connection-type nil)) ; Use a pipe instead of a pty
  ;;    (start-process "xdevenv-terminal" nil "xdevenv" "terminal"))

  (let ((inhibit-redisplay t))
    (if (active-minibuffer-window)
        (progn
          ;; Schedule shell-pop to run immediately after the abort finishes
          (run-at-time 0 nil (lambda ()
                               (when (fboundp 'shell-pop)
                                 ;; Clear the echo area to remove "Quit"
                                 (message nil)
                                 (call-interactively 'shell-pop))))
          (abort-recursive-edit))
      ;; If no minibuffer is active, just run shell-pop normally
      (when (fboundp 'shell-pop)
        (call-interactively 'shell-pop)))))

(unless noninteractive
  (global-set-key (kbd "M-RET") 'my-shell-pop)
  (global-set-key (kbd "M-<enter>") 'my-shell-pop)
  ;; (global-set-key (kbd "M-<return>") 'shell-pop)
  ;; (global-set-key (kbd "M-RET") 'vterm-toggle)
  ;; (global-set-key (kbd "M-<enter>") 'vterm-toggle)
  )

;; (evil-define-key '(normal visual) my-intercept-mode-map
;;   "{" 'evil-backward-paragraph
;;   "}" 'evil-forward-paragraph)

(require 'my-evil-intercept)

(evil-define-key 'normal my-intercept-mode-map
  (kbd "SPC") 'kirigami-open-fold)

(evil-define-key '(normal insert visual) my-intercept-mode-map
  (kbd "M-p") 'project-switch-project
  (kbd "M-RET") 'my-shell-pop
  (kbd "M-<enter>") 'my-shell-pop
  (kbd "M-<return>") 'my-shell-pop

  (kbd "M-x") 'execute-extended-command

  (kbd "M-o") 'previous-buffer
  (kbd "M-i") 'next-buffer

  (kbd "C-S-k") 'wizard-tab-bar-move-tab-backward
  (kbd "C-S-j") 'wizard-tab-bar-move-tab-forward
  (kbd "C-k") 'my-tab-previous
  (kbd "C-j") 'my-tab-next)

;;; Visual: Restore column

(defun evil--restore-column (orig-fun &rest args)
  "Ensure the cursor's column is restored after executing ORIG-FUN with ARGS."
  (let ((column (current-column)))
    (unwind-protect
        (apply orig-fun args)
      (move-to-column column))))

(advice-add 'evil-backward-section-begin :around #'evil--restore-column)
(advice-add 'evil-backward-section-end :around #'evil--restore-column)

;;; n/N (and M-n and M-N): Search and recenter

(evil-define-motion evilcursor-ex-search-next-recenter (count)
  "Go to the next occurrence."
  :type exclusive
  (evil-ex-search-next count)
  (recenter nil))

(evil-define-motion evilcursor-ex-search-previous-recenter (count)
  "Go the the previous occurrence."
  :type exclusive
  (evil-ex-search-previous count)
  (recenter nil))

(evil-define-key 'motion 'global
  (kbd "M-N") #'evilcursor-ex-search-previous-recenter
  (kbd "M-n") #'evilcursor-ex-search-next-recenter)

;;; Better evil-edit

(evil-define-command evil-edit (file &optional bang)
  "Open FILE using `wizard-tab-bar-find-file'.
If FILE is nil, reload the current buffer from disk.
When BANG is non-nil, discard modifications without confirmation."
  :repeat nil
  (interactive "<f><!>")
  (if file
      (if (file-directory-p file)
          (find-file file)
        (wizard-tab-bar-find-file file))
    (revert-buffer bang (or bang (not (buffer-modified-p))) t)
    (read-only-mode -1)))

;;; track eol

(setq evil-track-eol nil)

;; When navigating vertically with visual line movement commands such as
;; previous-visual-line or next-visual-line (or evil-previous-visual-line and
;; evil-next-visual-line when using Evil), the cursor may enter invisible text
;; if folded regions are present.
;;
;; This behavior occurs under the following conditions:
;; - End-of-line tracking is enabled and the cursor originates from a longer
;;   line. During vertical movement, the cursor attempts to preserve its
;;   logical column position, which can correspond to a location inside hidden
;;   content on the target line.
;; - line-move-ignore-invisible is set to nil, causing Emacs to include hidden
;;   or folded text during vertical movement rather than skipping it.
;;
;; The following ensures that vertical navigation never lands in invisible
;; text within folded regions, add the following to your configuration:
;; (setq track-eol nil)

;; (evil-define-command evilcursor-open-above (count)
;;   "Insert a new line above point, using current line's indentation.
;; The insertion will be repeated COUNT times.
;; This command temporarily disables `electric-indent-mode` to prevent automatic
;; re-indentation after inserting the copied indentation."
;;   :suppress-operator t
;;   (interactive "p")
;;   (let ((indentation (buffer-substring-no-properties
;;                       (pos-bol)
;;                       (progn (back-to-indentation) (point))))
;;         (electric-indent-mode nil))
;;     (evil-narrow-to-field
;;       (evil-open-above count)
;;       (delete-horizontal-space t)
;;       (insert indentation))))
;;
;; (define-key evil-normal-state-map "O" 'evilcursor-open-above)

;;; yank: Ignore invisible

;; NOTE: Using yank-excluded-properties to filter invisible ones is better.

;; (defun my-yank--filter-visible-substring
;;     (original-filter beg end &optional delete)
;;   "Return visible text between BEG and END using ORIGINAL-FILTER.
;; ORIGINAL-FILTER performs the extraction.
;; If DELETE is non-nil, delete the entire original region."
;;   (let* ((start (if (markerp beg) (marker-position beg) beg))
;;          (finish (if (markerp end) (marker-position end) end))
;;          (position (min start finish))
;;          (finish (max start finish))
;;          (chunks nil)
;;          (filter-buffer-substring-function original-filter))
;;     (save-excursion
;;       ;; Skip directly between changes to the invisible property.
;;       (while (< position finish)
;;         (let ((next-position
;;                (next-single-char-property-change
;;                 position 'invisible nil finish)))
;;           (unless (invisible-p position)
;;             (push
;;              (funcall original-filter position next-position nil)
;;              chunks))
;;           (setq position next-position)))
;;
;;       ;; Delete the complete region, including invisible characters.
;;       (when delete
;;         (delete-region start finish)))
;;
;;     (mapconcat #'identity (nreverse chunks) "")))
;;
;; (defun my-yank--ignore-invisible (original-function &rest arguments)
;;   "Call ORIGINAL-FUNCTION while excluding invisible text.
;; ARGUMENTS are passed directly to ORIGINAL-FUNCTION."
;;   (let ((filter-buffer-substring-function
;;          (apply-partially
;;           #'my-yank--filter-visible-substring
;;           filter-buffer-substring-function)))
;;     (apply original-function arguments)))
;;
;; (defun my-yank--add-invisible-filter-advice (function)
;;   "Add invisible-text filtering advice to FUNCTION."
;;   (unless (advice-member-p #'my-yank--ignore-invisible function)
;;     (advice-add function :around #'my-yank--ignore-invisible)))
;;
;; ;; Support vanilla Emacs copying and killing.
;; (with-eval-after-load 'simple
;;   (my-yank--add-invisible-filter-advice 'copy-region-as-kill)
;;   (my-yank--add-invisible-filter-advice 'kill-region))
;;
;; ;; Support Evil characterwise and linewise yanks.
;; (with-eval-after-load 'evil
;;   (my-yank--add-invisible-filter-advice 'evil-yank))

;;; DISABLED: Spell checker: Jinx or Flyspell

;; (defvar my-spell-checker 'ispell)

;; (use-package jinx
;;   :if (eq my-spell-checker 'jinx)
;;   :preface
;;
;;   (defun my-jinx-setup ()
;;     "Configure Jinx to ignore specific faces in programming modes."
;;     ;; Make the variable buffer-local first
;;     (let ((excluded-faces
;;            (cond
;;             ((or (derived-mode-p 'yaml-mode)
;;                  (derived-mode-p 'yaml-ts-mode))
;;              '(font-lock-comment-face
;;                font-lock-string-face
;;                ;; font-lock-doc-face
;;                ))
;;             ;; ((derived-mode-p 'emacs-lisp-mode)
;;             ;;  '(;; font-lock-comment-face ; TODO?
;;             ;;    font-lock-string-face
;;             ;;    ))
;;             ((derived-mode-p 'prog-mode)
;;              '(font-lock-comment-face
;;                font-lock-string-face
;;                ;; font-lock-doc-face
;;                )))))
;;       ;; Use setf to modify or insert the specific field for the current mode
;;       (when excluded-faces
;;         (make-local-variable 'jinx-exclude-faces)
;;         (setf (alist-get major-mode jinx-exclude-faces) excluded-faces))))
;;
;;   ;; (defun my-jinx-ignore-2-chars ()
;;   ;;   "Jinx: Ignore 2 characters."
;;   ;;   ;; Exclude words of 1-2 characters and common Elisp char literals
;;   ;;   (setq-local jinx-exclude-regexps
;;   ;;               (append jinx-exclude-regexps
;;   ;;                       '("\\b\\w\\{1,2\\}\\b"      ;; Any 1 or 2 char word
;;   ;;                         "\\?\\\\\\?[a-zA-Z]"))))
;;   ;; Ignore 2-character strings/words in Elisp
;;   ;; Catches for example "]s"
;;   ;; (add-hook 'emacs-lisp-mode-hook #'my-jinx-ignore-2-chars)
;;   )

;; Router functions to handle the active spell checker dynamically
;; (defun my-spell-correct ()
;;   "Correct spelling at point."
;;   (interactive)
;;   (if (and (eq my-spell-checker 'jinx)
;;            (fboundp 'jinx-correct)
;;            (bound-and-true-p jinx-mode))
;;       (call-interactively #'jinx-correct)
;;     (call-interactively #'ispell-word)))
;;
;; (defun my-spell-next ()
;;   "Jump to next spelling error."
;;   (interactive)
;;   (if (and (eq my-spell-checker 'jinx)
;;            (fboundp 'jinx-next)
;;            (bound-and-true-p jinx-mode))
;;       (call-interactively #'jinx-next)
;;     (call-interactively #'evil-next-flyspell-error)))
;;
;; (defun my-spell-previous ()
;;   "Jump to previous spelling error."
;;   (interactive)
;;   (if (and (eq my-spell-checker 'jinx)
;;            (fboundp 'jinx-previous)
;;            (bound-and-true-p jinx-mode))
;;       (call-interactively #'jinx-previous)
;;     (call-interactively #'evil-prev-flyspell-error)))
;;
;; (defun my-spell-add-word ()
;;   "Emulate Vim zg behavior for adding words."
;;   (interactive)
;;   (if (and (eq my-spell-checker 'jinx)
;;            (bound-and-true-p jinx-mode))
;;       (progn
;;         (message "Jinx: Press '+' (personal) or '*' (local) inside the correction menu.")
;;         (sit-for 1.5)
;;         (when (fboundp 'jinx-correct)
;;           (jinx-correct)))
;;     (call-interactively #'ispell-word)))

;; (with-eval-after-load 'evil
;;   ;; Override Evil's default normal maps
;;   (define-key evil-normal-state-map (kbd "z=") #'my-spell-correct)
;;   (define-key evil-normal-state-map (kbd "zg") #'my-spell-add-word)
;;
;;   ;; Override Evil's default motion maps
;;   (define-key evil-motion-state-map (kbd "]s") #'my-spell-next)
;;   (define-key evil-motion-state-map (kbd "[s") #'my-spell-previous)
;;
;;   ;; Hook the router functions into Evil's jump list
;;   (evil-add-command-properties #'my-spell-next :jump t)
;;   (evil-add-command-properties #'my-spell-previous :jump t))

;;; DISABLED: Only yank visible text

;; TODO article
;; (defun evilbuffer-buffer-substring-visible (beg end)
;;   "Return the visible text between BEG and END, excluding invisible regions."
;;   (let ((text ""))
;;     (save-excursion
;;       (goto-char beg)
;;       (while (< (point) end)
;;         (let* ((next (next-single-char-property-change (point) 'invisible nil end))
;;                (invis (invisible-p (point))))
;;           (unless invis
;;             (setq text (concat text (buffer-substring-no-properties (point) next))))
;;           (goto-char next))))
;;     text))
;;
;; (defun evilbuffer-substring--filter-visible (beg end &optional delete)
;;   "Filter for `filter-buffer-substring-function' that preserves visible text.
;;
;; BEG and END specify the region bounds. If DELETE is non-nil, the region is
;; deleted and its text is returned. Otherwise, the function returns only the
;; visible text between BEG and END, excluding regions with the invisible text
;; property.
;;
;; This function also respects the obsolete wrapper hook
;; `filter-buffer-substring-functions' via `with-wrapper-hook'. No filtering occurs
;; unless a wrapper hook is active."
;;   (subr--with-wrapper-hook-no-warnings
;;    filter-buffer-substring-function (beg end delete)
;;    (cond
;;     (delete
;;      (save-excursion
;;        (goto-char beg)
;;        (delete-and-extract-region beg end)))
;;
;;     (t
;;      (evilbuffer-buffer-substring-visible beg end)))))

;; Useful for yanking =text= in org mode. I do not want to include invisible
;; text
;; Disable
;; (setq filter-buffer-substring-function 'evilbuffer-substring--filter-visible)

;;; DISABLED: Manual recenter and scroll margin

;; (defun my-ensure-scroll-context (&rest _)
;;   "Ensure at least 5 lines of context around point after a motion.
;; This executes only when `scroll-margin' is less than or equal to 1."
;;   (let ((margin 5)
;;         (target-point nil))
;;     ;; Check if we are too close to the physical buffer boundaries
;;     ;; where window scrolling cannot provide the required margin.
;;     (save-excursion
;;       (let ((failed (forward-line (- margin))))
;;         (when (< failed 0)
;;           (setq target-point (progn (goto-char (point-min)) (forward-line margin) (point))))))
;;     (unless target-point
;;       (save-excursion
;;         (let ((failed (forward-line margin)))
;;           (when (> failed 0)
;;             (setq target-point (progn (goto-char (point-max)) (forward-line (- margin)) (point)))))))
;;     ;; If buffer boundaries lack context, move the cursor
;;     (when target-point
;;       (goto-char target-point))
;;
;;     ;; Trigger redisplay to update point visibility and window properties
;;     ;; after the movement command has executed.
;;     (redisplay)
;;     (when-let ((posn (posn-at-point)))
;;       (let* ((row (cdr (posn-col-row posn)))
;;              (win-height (window-text-height)))
;;         (cond
;;          ;; Point is too close to the top
;;          ((< row margin)
;;           (let ((current-start (window-start)))
;;             (set-window-start nil (save-excursion
;;                                     (goto-char current-start)
;;                                     (forward-line (- row margin))
;;                                     (point)))))
;;          ;; Point is too close to the bottom
;;          ;; Subtract 1 because rows are zero-indexed
;;          ((> row (- win-height margin 1))
;;           ;; Negative recenter counts from the bottom upwards.
;;           ;; -(margin + 1) ensures exactly 'margin' lines are visible below.
;;           (let ((current-start (window-start))
;;                 (delta (- row (- win-height margin 1))))
;;             (set-window-start nil (save-excursion
;;                                     (goto-char current-start)
;;                                     (forward-line delta)
;;                                     (point))))))))))

;; (with-eval-after-load 'log-view
;;   (when (fboundp 'my-ensure-scroll-context)
;;     ;; vc-print-log
;;     (advice-add 'log-view-msg-next :after #'my-ensure-scroll-context)
;;     (advice-add 'log-view-msg-prev :after #'my-ensure-scroll-context)))
;; (advice-add 'evil-goto-line :after #'my-ensure-scroll-context)
;; (advice-add 'evil-goto-first-line :after #'my-ensure-scroll-context)


;;; DISABLED: cursor color

;; (setq evil-normal-state-cursor '("#DD0000" box))
;; (setq evil-insert-state-cursor '("#DD0000" bar))
;; (setq evil-visual-state-cursor '("#DD0000" hbar))
;; (evil-refresh-cursor)

;; cursor global

;; (defvar-local my-local-cursor-cookie nil
;;   "Stores the cookie for buffer-local cursor face remapping.")

;; (defun my-set-local-cursor (color shape)
;;   "Set the cursor COLOR and SHAPE locally in the current buffer.
;; Handles both standard Emacs built-in behavior and Evil mode."
;;
;;   ;; 1. Standard Emacs shape
;;   ;; (setq-local cursor-type shape)
;;
;;   ;; 2. Standard Emacs color
;;   (when my-local-cursor-cookie
;;     (face-remap-remove-relative my-local-cursor-cookie))
;;   (setq my-local-cursor-cookie
;;         (face-remap-add-relative 'cursor :background color))
;;
;;   ;; 3. Evil mode color and shape
;;   (when (bound-and-true-p evil-local-mode)
;;     (let ((cursor-spec (list color shape)))
;;       (setq-local evil-normal-state-cursor cursor-spec)
;;       (setq-local evil-insert-state-cursor cursor-spec)
;;       (setq-local evil-visual-state-cursor cursor-spec)
;;       (setq-local evil-replace-state-cursor cursor-spec)
;;       (setq-local evil-operator-state-cursor cursor-spec)
;;       (setq-local evil-motion-state-cursor cursor-spec)
;;       (setq-local evil-emacs-state-cursor cursor-spec)
;;       (evil-refresh-cursor))))

;;; DISABLED: Packages

;; (use-package tabgo
;;   :commands tabgo
;;   :bind (("M-z" . tabgo)
;;          ("M-t" . tabgo)))
;;
;; (evil-define-key 'normal 'global (kbd "gt") #'tabgo)

;; TODO: Contribute to evil-match it to add tree-sitter

;;; Provide

(provide 'my-config-evil)

;; Local variables:
;; byte-compile-warnings: (not lexical free-vars)
;; env-allow-syntax-checker-package-lint: nil
;; End:

;;; my-config-evil.el ends here
