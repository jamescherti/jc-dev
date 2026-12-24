;;; sub-project.el --- project -*- lexical-binding: t -*-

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

;;; use-package project

(require 'my-defun)
(require 'lightemacs)

(use-package project
  :ensure nil
  :commands (project--read-project-list
             ;; project-find-file
             ;; project-display-buffer-other-frame
             ;; project-list-buffers
             ;; project-switch-to-buffer
             ;; project-forget-project
             ;; project-recompile
             ;; project-shell-command
             ;; project-kill-buffers
             ;; project-any-command
             ;; project-or-external-find-file
             ;; project-forget-zombie-projects
             ;; project-switch-project
             ;; project-async-shell-command
             ;; project-compile
             ;; project-other-window-command
             ;; project-shell
             ;; project-other-frame-command
             ;; project-query-replace-regexp
             ;; project-find-regexp
             ;; project-other-tab-command
             ;; project-dired
             ;; project-search
             ;; project-eshell
             ;; project-or-external-find-regexp
             ;; project-remember-projects-under
             ;; project-execute-extended-command
             ;; project-display-buffer
             ;; project-forget-projects-under
             ;; project-find-dir
             ;; project-prefix-or-any-command
             ;; project-vc-dir
             )
  :functions (project--ensure-read-project-list
              project--file-completion-table)

  :init
  ;; Add this to your configuration to immediately prompt for a file within the
  ;; selected project:
  (setq project-switch-commands 'project-dired)

  :config
  ;; Exclusions
  ;; Add a predicate to exclude any project rooted in the package directory
  (setq project-list-exclude nil)
  (add-to-list 'project-list-exclude
               (lambda (project)
                 (file-in-directory-p (project-root project) package-user-dir))))

;;; Markers

;; This is also useful for eglot
(setq project-vc-extra-root-markers '("setup.py"
                                      "pyproject.toml"
                                      ".project"
                                      ".git"))

(defun sub-project-try-markers (directory)
  "Return a transient project for DIRECTORY using marker files before VC root."
  (let ((marker-root (locate-dominating-file
                      directory
                      (lambda (parent)
                        (seq-some
                         (lambda (marker)
                           (file-exists-p (expand-file-name marker parent)))
                         project-vc-extra-root-markers)))))
    (when marker-root
      (cons 'transient marker-root))))

(setq project-find-functions nil)
(add-hook 'project-find-functions #'sub-project-try-markers -10)

;;; Project or git top level

(defun sub-project-find-root ()
  "Open the project or repository root directory.
Prefer the project root reported by `project-current' when available, and
fall back to `vc-root-dir' for version-controlled directories."
  (interactive)
  (let* ((current-project (project-current nil))
         (project-root (when current-project
                         (project-root current-project)))
         (target-dir (or project-root
                         (vc-root-dir))))
    (if (and target-dir
             (file-directory-p target-dir))
        (find-file target-dir)
      (user-error "Project or Git root directory not found"))))

;;; Load project list

;; This code overrides the default project loading behavior in `project.el' to
;; support merging known projects from multiple list files.
;;
;; It does the following:
;; - Tracks file modification times (mtimes) to ensure project list files are
;;   only read from disk when they have actually been modified.
;; - Provides a mechanism to append projects from additional files (such as an
;;   auto-generated list) into the global `project--list'. Note that loading
;;   from the secondary file (`my-project-list-file-auto') is currently
;;   disabled.
;; - Sanitizes the combined project list by normalizing all directory paths
;;   (expanding paths, appending trailing slashes, and abbreviating home dirs).
;; - Removes any duplicate projects that might occur from merging multiple
;; lists.
;; - Injects this custom logic by completely overriding the standard
;;   `project--ensure-read-project-list' function using `advice-add'.

;; (defvar my-project-list-file-auto (when (boundp 'lightemacs-var-directory)
;;                                     (expand-file-name "projects-auto"
;;                                                       lightemacs-var-directory))
;;   "Automatically generated project list.")

;; The project list
;; Already configured in mod-misc
;; (setq project-list-file (when (boundp 'lightemacs-var-directory)
;;                           (expand-file-name "projects" lightemacs-var-directory)))

;; (setq project-list-file (when (boundp 'lightemacs-var-directory)
;;                           (expand-file-name "projects-auto" lightemacs-var-directory)))

(defvar my-project-list-file-auto-mtime nil
  "Stores the last known modification time of the file.")

(defvar project-list-file-mtime nil
  "Stores the last known modification time of the file.")

(defvar my-project-name-cache nil
  "Cache for the current project name.")
(put 'my-project-name-cache 'risky-local-variable t)

(defun my-project-append-to-project-list (file)
  "Append project list from FILE."
  (when (eq project--list 'unset)
    (setq project--list nil))

  (let ((loaded-project-list nil))
    ;; Load project list
    (let ((project-list-file file)
          (project--list nil))
      (when (fboundp 'project--read-project-list)
        (project--read-project-list))
      (setq loaded-project-list (copy-sequence project--list)))

    (when loaded-project-list
      (setq project--list (append project--list
                                  loaded-project-list))
      project--list)))

(defun my-project--maybe-append (file mtime-var)
  "Append projects from FILE if it exists and has changed.
MTIME-VAR is a symbol storing the last known modification time."
  (when (file-regular-p file)
    (let ((attrs (file-attributes file))
          (mtime (symbol-value mtime-var)))
      (unless (equal (file-attribute-modification-time attrs) mtime)
        (my-project-append-to-project-list file)
        (set mtime-var (file-attribute-modification-time attrs))))))

(defun my-project--cleanup ()
  "Normalize, abbreviate, and deduplicate the global project list."
  (when (and project--list (not (eq project--list 'unset)))
    (setq project--list
          (mapcar (lambda (project)
                    (let* ((dir (if (listp project) (car project) project))
                           (abbr-dir (abbreviate-file-name
                                      (file-name-as-directory
                                       (expand-file-name dir)))))
                      (if (listp project)
                          (list abbr-dir)
                        abbr-dir)))
                  project--list))

    ;; Remove duplicate projects
    (setq project--list (delete-dups project--list))))

(defun my-project--project--ensure-read-project-list ()
  "Initialize `project--list' by loading projects."
  ;; (my-project--maybe-append project-list-file 'project-list-file-mtime)
  ;; Disable projects auto
  (my-project--maybe-append my-project-list-file-auto 'my-project-list-file-auto-mtime)
  (my-project--cleanup))

(with-eval-after-load 'project
  (advice-add 'project--ensure-read-project-list
              :override #'my-project--project--ensure-read-project-list))

;;; Project dir / name (Used by the modeline)

(defvar my-project-name-enable-cache t
  "Cache the project name.")

(defvar-local my-project-name-cache nil
  "Buffer-local cache for the project name.")

(defun my-project-name ()
  "Return the project name or nil if the project name cannot be found."
  (if (and my-project-name-enable-cache (boundp 'my-project-name-cache) my-project-name-cache)
      my-project-name-cache
    (let ((project-name (let ((project-root (my-project-root-dir)))
                          (when project-root
                            (file-name-nondirectory (directory-file-name project-root))))))
      (if project-name
          (progn
            (setq-local my-project-name-cache project-name)
            project-name)
        (setq-local my-project-name-cache nil)))))

;;; DISABLED: Project dabbrev

(defun my-project-dabbrev-friend-buffer (other-buffer)
  "Check if OTHER-BUFFER has the same project as the current project."
  (and
   ;; Same major mode
   (eq major-mode
       (with-current-buffer other-buffer
         major-mode))
   ;; Same project name
   (let ((project1 (with-current-buffer other-buffer
                     (my-project-name)))
         (project2 (my-project-name)))
     (and project1
          project2
          (string= project1 project2)))))

(setq dabbrev-friend-buffer-function 'my-project-dabbrev-friend-buffer)

;;; DISABLED: Project tab group

(defvar my-project-change-tab-group-name nil
  "Enable automatically changing the project tab group.")

(when my-project-change-tab-group-name
  (setq vim-tab-bar-show-groups t))

(defun my-project-change-tab-group (&rest _args)
  "Change the project in the tab group.

_ARGS are ignored to allow the function to be used in various hooks."
  ;; Tab bar project
  (when my-project-change-tab-group-name
    (let ((buffer-name (buffer-name))
          (my-project-name-enable-cache nil))
      (when (and (not (minibufferp))
                 (fboundp 'tab-bar--current-tab)
                 (fboundp 'tab-bar-change-tab-group))
        (let ((project-name (my-project-name)))

          (when (or (not project-name)
                    (string= project-name ""))
            (if (or (string-prefix-p "*" buffer-name)
                    (string-prefix-p " *" buffer-name)
                    (derived-mode-p 'special-mode))
                (setq project-name "Special")
              (setq project-name "Misc")))

          (let ((current-group (alist-get 'group (tab-bar--current-tab))))
            (unless (string= current-group project-name)
              (tab-bar-change-tab-group project-name)
              (tab-bar-move-tab-to-group)
              (force-mode-line-update))))))))

;; void variable project TODO
(when my-project-change-tab-group-name
  (add-hook 'window-selection-change-functions #'my-project-change-tab-group)
  (add-hook 'dired-mode-hook #'my-project-change-tab-group)
  (add-hook 'find-file-hook #'my-project-change-tab-group)
  (add-hook 'window-buffer-change-functions #'my-project-change-tab-group))

;;; DISABLED: project selector

;; (defun my-project-prompt-project-dir ()
;;   "Prompt the user to select a directory from known project roots.
;; Displays paths without trailing slashes for a cleaner UI."
;;   (when (and (fboundp 'project--ensure-read-project-list)
;;              (fboundp 'project--write-project-list))
;;     (project--ensure-read-project-list)
;;     (let* ((roots (project-known-project-roots))
;;            ;; Strip trailing slashes for the completion UI
;;            (display-roots (mapcar (lambda (dir)
;;                                     (if (string-suffix-p "/" dir)
;;                                         (substring dir 0 -1)
;;                                       dir))
;;                                   roots))
;;            ;; Pass the clean strings to the completion table
;;            (table (lambda (string pred action)
;;                     (if (eq action 'metadata)
;;                         '(metadata (category . project))
;;                       (complete-with-action action display-roots string pred))))
;;            (project-dir ""))
;;       (while (equal project-dir "")
;;         (setq project-dir
;;               (let (history-add-new-input)
;;                 (completing-read "Select project: " table nil t))))
;;       ;; 3. Re-add the trailing slash so project.el caches correctly
;;       (file-name-as-directory project-dir))))

;; (unless noninteractive
;;   (setq project-prompter #'my-project-prompt-project-dir))

;; (defun my-project-prompt-project-dir ()
;;   "Prompt the user to select a directory from the known project roots.
;; This functions like the built-in `project-prompt-project-dir', but with the
;; following differences:
;; - Does not include the `... (choose a dir)` option.
;; - Automatically reloads the project list.
;; The selection is limited to projects already listed in the project database; see
;; `project-list-file'."
;;   (when (and (fboundp 'project--ensure-read-project-list)
;;              (fboundp 'project--file-completion-table)
;;              (fboundp 'project--write-project-list))
;;     (let* ((project--dir-history (project-known-project-roots))
;;            ;; Just using this for the category (substring completion style).
;;            (choices (lambda (string pred action)
;;                       (if (eq action 'metadata)
;;                           '(metadata (category . project))
;;                         (complete-with-action action project--dir-history string pred))))
;;            (project-dir ""))
;;       (while (equal project-dir "")
;;         ;; If the user simply pressed RET, do this again until they don't.
;;         (setq project-dir
;;               (let (history-add-new-input)
;;                 (completing-read "Select project: " choices nil t nil
;;                                  'project--dir-history))))
;;       project-dir)))

;;; DISABLED: forget excluded

;; TODO patch Emacs?

;; (defun my-project-forget-excluded-projects ()
;;   "Remove projects matching `project-list-exclude' from the known projects list."
;;   (interactive)
;;   (when (and (fboundp 'project--find-in-directory)
;;              (fboundp 'project--write-project-list))
;;     (dolist (proj (project-known-project-roots))
;;       (let ((pr (project--find-in-directory proj)))
;;         (when (seq-some (lambda (rule)
;;                           (if (functionp rule)
;;                               (and pr (funcall rule pr))
;;                             (string-match-p rule proj)))
;;                         project-list-exclude)
;;           (project-forget-project proj))))))

;; TODO can this be useful somewhere?
;; (let ((project-list-length (length project--list)))
;;   (my-project-forget-excluded-projects)
;;   (when (/= (length project--list) project-list-length)
;;     (project--write-project-list)))

;;; DISABLED: my-project--project--ensure-read-project-list

;; (defun my-project--project--ensure-read-project-list ()
;;   "Initialize `project--list' by loading projects."
;;   ;; Project list
;;   (when (and (file-exists-p project-list-file)
;;              (or (not project-list-file-mtime)  ; First time
;;                  (not (equal (file-attribute-modification-time
;;                               (file-attributes project-list-file))
;;                              project-list-file-mtime))))
;;     ;; File: `project-list-file'
;;     (my-project-append-to-project-list project-list-file)
;;     ;; Update modtime of the main file that is not automatically generated
;;     (setq project-list-file-mtime
;;           (file-attribute-modification-time
;;            (file-attributes project-list-file))))
;;
;;   ;; Project list auto
;;   (when (and (file-exists-p my-project-list-file-auto)
;;              (or (not my-project-list-file-auto-mtime)  ; First time
;;                  (and (not (equal (file-attribute-modification-time
;;                                    (file-attributes my-project-list-file-auto))
;;                                   my-project-list-file-auto-mtime)))))
;;     ;; File: `my-project-list-file-auto'
;;     (my-project-append-to-project-list my-project-list-file-auto)
;;     (setq my-project-list-file-auto-mtime
;;           (file-attribute-modification-time
;;            (file-attributes my-project-list-file-auto))))
;;
;;   ;; Cleanup
;;   (my-project--cleanup))

;;; DISABLED: misc

;;------------------------------------------
;; Switch to projects
;;------------------------------------------
;;
;; (progn
;;   (defun my-project-switch-project-find-file (dir)
;;     "Switch to another project using (find-file)."
;;     (interactive (list (my-project-prompt-project-dir)))
;;     (find-file dir))
;;
;;   )

;;------------------------------------------
;; Project add (learn)
;;------------------------------------------
;; (defun my-project-display-root-dir ()
;;   "Display the root directory of a project."
;;   (interactive)
;;   (message "%s" (my-project-root-dir)))

;; (defun my-project-add ()
;;   "Find the project root add it to known projects."
;;   (interactive)
;;   (when-let* ((root (my-project-root-dir)))
;;     (project-remember-project (cons 'transient root))
;;     ;; (when root
;;     ;;   ;; Load the list (not the auto one)
;;     ;;   (let ((project--list nil))
;;     ;;     ;; (my-project-append-to-project-list project-list-file)
;;     ;;     ;; TODO use the backup thing
;;     ;;     (message "Add project: %s" root)
;;     ;;     (project-remember-project (cons 'transient root))))
;;     ))
;;
;; (defun my-project-forget ()
;;   "Forget the project at the current buffer's directory."
;;   (interactive)
;;   (let* ((root (my-project-root-dir)))
;;     (when root
;;       (project-forget-project root)
;;       (message "Forgot project: %s" root))))

;;; DISABLED: Switch to the project

;; (defun my-project-switch-project (dir)
;;   "Prompt for a project, then switch to a window/tab containing it or edit it.
;; DIR is the project directory."
;;   (interactive (list (funcall project-prompter)))
;;
;;   (let* ((proj (project-current t dir))
;;          (root (project-root proj))
;;          (project-bufs (project-buffers proj))
;;          ;; Set up the environment for the fallback find-file context
;;          (default-directory root)
;;          (project-current-directory-override dir))
;;
;;     ;; Pass the project buffers and the root fallback file to the jumper
;;     (my-jump-to-buffers-or-open project-bufs root nil)))

;;; DISABLED: auto add

;; (require 'project)
;;
;; (defun sub-project-auto-remember ()
;;   "Automatically add the current project to the known projects list.
;; Only adds the project if the root directory contains a `.project` file."
;;   (when-let* ((proj (project-current nil))
;;               (root (project-root proj)))
;;     (when (file-exists-p (expand-file-name ".project" root))
;;       (project-remember-project proj))))
;;
;; ;; Trigger when opening a file
;; (add-hook 'find-file-hook #'sub-project-auto-remember)
;;
;; ;; Trigger when opening a directory in dired
;; (add-hook 'dired-mode-hook #'sub-project-auto-remember)

;;; Provide

(provide 'sub-project)

;; Local variables:
;; byte-compile-warnings: (not lexical free-vars)
;; env-allow-syntax-checker-package-lint: nil
;; End:

;;; sub-project.el ends here
