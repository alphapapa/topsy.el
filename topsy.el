;;; topsy.el --- Simple sticky header  -*- lexical-binding: t; -*-

;; Copyright (C) 2021  Adam Porter

;; Author: Adam Porter <adam@alphapapa.net>
;; URL: https://github.com/alphapapa/topsy.el
;; Version: 0.1-pre
;; Package-Requires: ((emacs "26.3") (compat "29.1"))
;; Keywords: convenience

;;;; License:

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

;; This library shows a sticky header at the top of the window,
;; intended as a simple alternative to `semantic-stickyfunc-mode'.
;; The header shows which top-level definition or form the top line of
;; the window is within.

;; Mode-specific functions may be added to `topsy-mode-functions'.

;; NOTE: For Org mode buffers, please use org-sticky-header:
;; <https://github.com/alphapapa/org-sticky-header>.

;;; Code:

;;;; Requirements

(require 'cl-lib)
(require 'subr-x)

(eval-when-compile
  (require 'eieio)
  (require 'magit-section nil t))

(require 'compat)

;;;; Variables

(defconst topsy-header-line-format
  '(:eval (list (propertize " " 'display '((space :align-to 0)))
                (funcall topsy-fn)))
  "The header line format used by `topsy-mode'.")
(put 'topsy-header-line-format 'risky-local-variable t)

(defvar-local topsy-old-hlf nil
  "Preserves the old value of `header-line-format'.")

(defvar-local topsy-fn nil
  "Function that returns the header in a buffer.")

;;;; Customization

(defgroup topsy nil
  "Show a sticky header at the top of the window.
The header shows which definition the top line of the window is
within.  Intended as a simple alternative to
`semantic-stickyfunc-mode`."
  :group 'convenience)

(defcustom topsy-mode-functions
  '((emacs-lisp-mode . topsy--beginning-of-defun)
    (magit-section-mode . topsy--magit-section)
    (org-mode . (lambda ()
                  "topsy: Please use package `org-sticky-header' for Org mode"))
    (python-mode . topsy--python)
    (nil . topsy--beginning-of-defun))
  "Alist mapping major modes to functions.
Each function provides the sticky header string in a mode.  The
nil key defines the default function."
  :type '(alist :key-type symbol
                :value-type function))

;;;; Commands

;;;###autoload
(define-minor-mode topsy-mode
  "Minor mode to show a simple sticky header.
With prefix argument ARG, turn on if positive, otherwise off.
Return non-nil if the minor mode is enabled."
  :group 'topsy
  (if topsy-mode
      (progn
        (when (and (local-variable-p 'header-line-format (current-buffer))
                   (not (eq header-line-format topsy-header-line-format)))
          ;; Save previous buffer local value of header line format.
          (setf topsy-old-hlf header-line-format))
        ;; Enable the mode
        (setf topsy-fn (or (alist-get major-mode topsy-mode-functions)
                           (alist-get nil topsy-mode-functions))
              header-line-format 'topsy-header-line-format))
    ;; Disable mode
    (when (eq header-line-format 'topsy-header-line-format)
      ;; Restore previous buffer local value of header line format if
      ;; the current one is the sticky func one.
      (kill-local-variable 'header-line-format)
      (when topsy-old-hlf
        (setf header-line-format topsy-old-hlf
              topsy-old-hlf nil)))))

;;;; Functions

(defun topsy--beginning-of-defun ()
  "Return the line moved to by `beginning-of-defun'."
  (when (> (window-start) 1)
    (save-excursion
      (goto-char (window-start))
      (beginning-of-defun)
      (font-lock-ensure (point) (pos-eol))
      (buffer-substring (point) (pos-eol)))))

(declare-function magit-current-section "magit-section" nil t)
(declare-function magit-section-ident "magit-section" nil t)
(declare-function magit-section-up "magit-section" nil t)
(declare-function eieio-oref "eieio-core" nil t)
(defun topsy--magit-section ()
  "Return the header line in a `magit-section-mode' buffer."
  (cl-labels ((level-of (section)
                (length (magit-section-ident section)))
              (parent-of (section)
                (save-excursion
                  (goto-char (eieio-oref section 'start))
                  (let ((old-level (level-of section))
                        (old-pos (point)))
                    (magit-section-up)
                    (when (and (/= old-level (level-of (magit-current-section)))
                               (/= old-pos (point)))
                      (magit-current-section))))))
    (save-excursion
      (goto-char (window-start))
      (when-let (strings
		 (cl-loop with current-section = (magit-current-section)
                          when (and (oref current-section content)
                                    (/= (window-start) (eieio-oref current-section 'start)))
                          collect (string-trim
				   (buffer-substring
				    (eieio-oref current-section 'start)
				    (eieio-oref current-section 'content)))
                          for parent-section = (parent-of current-section)
                          while parent-section
                          do (setf current-section parent-section)))
	(string-join strings " « ")))))

(cl-defun topsy--beginning-of-defun-lineage
    (&key (name-fn (lambda () (buffer-substring (point) (pos-eol))))
          (up-fn #'beginning-of-defun))
  "Return a header line showing the lineage of `beginning-of-defun'.
NAME-FN returns the string at each definition.  UP-FN moves up in
the tree."
  (cl-macrolet ((movesp (form)
                  (let ((pos-var (gensym "pos-var")))
                    `(let ((,pos-var (point)))
                       ,form
                       (/= ,pos-var (point))))))
    (when (> (window-start) 1)
      (save-excursion
        (goto-char (window-start))
        (cl-loop collect (funcall name-fn)
                 into strings
                 while (movesp (funcall up-fn))
                 finally return (string-join strings " ‹ "))))))

(defun topsy--python ()
  "Return a header line for a Python buffer."
  (declare-function python-imenu--get-defun-type-name "python")
  (declare-function python-nav-backward-up-list "python")
  (topsy--beginning-of-defun-lineage
   :up-fn (lambda ()
            (back-to-indentation)
            (python-nav-backward-up-list))
   :name-fn (lambda ()
              ;; TODO: Handle nested functions.
              (let ((regexp (eval-when-compile
                              (require 'python)
                              (python-rx line-start (* space) (group defun)
                                         (+ sp-bsnl)
                                         (group symbol-name)))))
                (if (looking-at regexp)
                    (progn
                      (font-lock-ensure (point) (pos-eol))
                      (when (looking-at regexp)
                        (concat (match-string 1) " " (match-string 2))))
                  ;; `beginning-of-defun' behaves differently depending on whether
                  ;; point is already at the beginning of the defun: if not, it moves
                  ;; back to it; if so, it moves to the previous definition.  There
                  ;; seems to be no "at definition's first line" predicate, so we
                  ;; test whether Imenu can get the definition type and name on the
                  ;; current line: if not, we need to call `beginning-of-defun'.
                  (beginning-of-defun)
                  (font-lock-ensure (point) (pos-eol))
                  (when (looking-at regexp)
                    (concat (match-string 1) " " (match-string 2))))))))

;;;; Footer

(provide 'topsy)

;;; topsy.el ends here
