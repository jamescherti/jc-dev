;;; mod-hideshow.el --- Better Folds -*- lexical-binding: t -*-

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
;; This package provides enhanced folding and unfolding capabilities in Emacs.
;; It offers a more intuitive commands to manipulate code and text folds.

;;; Code:

;;; Require

(require 'evil)
(require 'hideshow)
(require 'kirigami)
(require 'cl-lib)

;;; TODO IT DOESNT WORK: add to kirigami for all modes

;; (defun kirigami--make-window-start-visible (&optional window)
;;   "Ensure WINDOW's start position is visible.
;; WINDOW defaults to the selected window."
;;   (interactive)
;;   (let ((window (or window (selected-window))))
;;     (when (window-live-p window)
;;       (with-current-buffer (window-buffer window)
;;         (let ((start (window-start window)))
;;           (when (invisible-p start)
;;             (set-window-start
;;              window
;;              (previous-single-char-property-change
;;               start 'invisible nil (point-min)))))
;;
;;         (let ((make-window-start-visible t))
;;           (force-window-update window)
;;           (redisplay))))))

;;; hideshow

(setq
 ;; hs-display-lines-hidden t
 hs-allow-nesting t
 hs-hide-comments-when-hiding-all t)

;; (setq hs-show-indicators t
;;       hs-indicator-type 'fringe)

;; Display line counts
;; (with-eval-after-load 'hideshow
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

;;; TODO add this code to kirigami

(defun my-hs-hide-all-recursively--hide-block ()
  "Hide the current block after recursively hiding its children."
  (let ((comment-reg
         (and hs-hide-comments-when-hiding-all
              (funcall hs-inside-comment-predicate))))
    (if comment-reg
        (hs-hide-block-at-point comment-reg)
      (let ((block-start (point))
            (block (hs-block-positions)))
        (when block
          ;; Hide all nested blocks first.
          (hs-hide-level-recursive
           1 (car block) (cadr block)
           hs-hide-comments-when-hiding-all
           #'my-hs-hide-all-recursively--hide-block)

          ;; Hide the current block after its children.
          (goto-char block-start)
          (hs-hide-block-at-point)
          (goto-char (cadr block)))))))

(defun my-hs-hide-all-recursively ()
  "Recursively hide all Hideshow blocks in the current buffer."
  (interactive)
  (unless hs-minor-mode
    (user-error "Hideshow mode is not enabled"))

  (hs-life-goes-on
   ;; Remove existing folds before rebuilding the nested folds.
   (let ((hs-allow-nesting nil))
     (hs-discard-overlays (point-min) (point-max)))

   ;; Keep nested folds when an outer block is revealed.
   (setq-local hs-allow-nesting t)

   ;; Recursively hide every block.
   (hs-hide-level-recursive
    1 (point-min) (point-max)
    hs-hide-comments-when-hiding-all
    #'my-hs-hide-all-recursively--hide-block)

   (run-hooks 'hs-hide-hook)))

(defun my-hs-hide-block-recursively ()
  "Recursively hide the block at point, including nested blocks."
  (interactive)
  (unless hs-minor-mode
    (user-error "Hideshow mode is not enabled"))

  (hs-life-goes-on
   (let ((comment-reg (funcall hs-inside-comment-predicate)))
     (cond
      ((and comment-reg
            (not (apply #'hs-hideable-region-p comment-reg)))
       (user-error "Not enough comment lines to hide"))

      (comment-reg
       (hs-hide-block-at-point comment-reg))

      ((hs-get-near-block)
       (setq-local hs-allow-nesting t)
       (my-hs-hide-all-recursively--hide-block))

      (t
       (user-error "No foldable block at point"))))

   (run-hooks 'hs-hide-hook)))

(defun my-kirigami-hs-close-all ()
  "Recursively hide all Hideshow blocks."
  (kirigami--call-preserve-column
   'my-hs-hide-all-recursively)

  ;; (kirigami--make-window-start-visible)
  ;; (run-with-timer 0 nil #'kirigami--make-window-start-visible)
  )

(defun my-kirigami-hs-close ()
  "Recursively hide the Hideshow block at point."
  (kirigami--call-preserve-column
   'my-hs-hide-block-recursively)

  ;; (kirigami--make-window-start-visible)
  ;; (run-with-timer 0 nil #'kirigami--make-window-start-visible)
  )

(let ((handler
       (cl-find-if
        (lambda (entry)
          (memq 'hs-minor-mode (car entry)))
        kirigami-fold-list)))

  (when handler
    (setcdr handler
            (plist-put (cdr handler)
                       :close-all
                       #'my-kirigami-hs-close-all))

    (setcdr handler
            (plist-put (cdr handler)
                       :close
                       #'my-kirigami-hs-close))))

;;; Provide

(provide 'mod-hideshow)

;;; mod-hideshow.el ends here
