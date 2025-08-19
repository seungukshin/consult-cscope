;;; consult-cscope.el --- The cscope integration with consult -*- lexical-binding: t -*-

;; Copyright (C) 2025 Seunguk Shin

;; Author: Seunguk Shin <seunguk.shin@gmail.com>
;; Created: 2025
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (consult "0.33"))
;; SPDX-License-Identifier: MIT
;; URL: https://github.com/seungukshin/consult-cscope
;; Keywords: cscope, consult

;; This file is part of GNU Emacs.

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

;; update Consult implements a set of `consult-<thing>' commands, which aim to
;; improve the way you use Emacs.  The commands are founded on
;; `completing-read', which selects from a list of candidate strings.
;; Consult provides an enhanced buffer switcher `consult-buffer' and
;; search and navigation commands like `consult-imenu' and
;; `consult-line'.  Searching through multiple files is supported by the
;; asynchronous `consult-grep' command.  Many Consult commands support
;; previewing candidates.  If a candidate is selected in the completion
;; view, the buffer shows the candidate immediately.

;;; Code:

(eval-when-compile
  (require 'cl-lib)
  (require 'subr-x))
(require 'consult)

;;; Customization

(defgroup consult-cscope nil
  "Options for `consult-cscope'."
  :group 'consult)

(defcustom consult-cscope-program "cscope"
  "The name of cscope executable."
  :type 'string)

(defcustom consult-cscope-database "cscope.out"
  "The name of the cscope database file."
  :type 'string)

(defcustom consult-cscope-args "-dL"
  "Command line arguments for cscope."
  :type 'string)

(defconst consult-cscope-match-regexp
  "\\`\\([^ ]+\\) \\([^ ]+\\) \\([0-9]+\\) \\(.*\\)"
  "Regexp used to match file, line, and function of cscope output.")

;;; Input history variables

(defvar consult-cscope-history nil)

(defvar consult-cscope-marker-ring-length 16)

(defvar consult-cscope-marker-ring (make-ring consult-cscope-marker-ring-length))

(defvar consult-cscope-marker nil)

(defvar consult-cscope-mode-name " Consult cscope")

(defvar consult-cscope-mode-map (make-sparse-keymap))

;;; consult-cscope

(defun consult--cscope-position (cand &optional find-file)
  "Return the cscope position marker for CAND.
FIND-FILE is the file open function, defaulting to `find-file-noselect'.
column cannot be calculated because cscope removes leading spaces"
  (when cand
    (let* ((file-end (next-single-property-change 0 'face cand))
           (line-end (next-single-property-change (1+ file-end) 'face cand))
           (file (substring-no-properties cand 0 file-end))
           (line (string-to-number (substring-no-properties cand (+ 1 file-end) line-end))))
      (consult--marker-from-line-column
       (funcall (or find-file #'consult--file-action) file) line 0))))

(defun consult--cscope-state ()
  "Cscope state function."
  (let ((open (consult--temporary-files))
        (jump (consult--jump-state)))
    (lambda (action cand)
      (unless cand
        (funcall open))
      (when (and (eq action 'return)
		 cand
		 consult-cscope-marker)
	(ring-insert consult-cscope-marker-ring consult-cscope-marker)
	(setq consult-cscope-marker nil))
      (funcall jump action (consult--cscope-position
                            cand
                            (and (not (eq action 'return)) open))))))

(defun consult--cscope-format (builder)
  "Async function highlighting cscope match results.
BUILDER is the command line builder function."
  (consult--async-transform-by-input
   (lambda (input)
     (let ((highlight (cdr (funcall builder input))))
       (lambda (cands)
         (let (result)
           (save-match-data
             (dolist (str cands (nreverse result))
               (when (string-match consult-cscope-match-regexp str)
                 (let* ((file (match-string 1 str))
			(func (match-string 2 str))
			(line (match-string 3 str))
			(content (match-string 4 str)))
                   (when (and consult-grep-max-columns
                              (length> content consult-grep-max-columns))
                     (setq content (substring content 0 consult-grep-max-columns)))
                   (when highlight
                     (funcall highlight content))
                   (setq str (format "%s:%s:%s: %s"
                                     (propertize file 'face 'consult-file)
                                     (propertize line 'face 'consult-line-number)
                                     (propertize func 'face 'consult-grep-context)
                                     content))
		   (push str result)))))))))))

(defun consult--cscope-make-builder (db-file type)
  "Build cscope command line with DB-FILE and TYPE."
  (lambda (input)
    (pcase-let* ((cmd (split-string-and-unquote
		       (format "%s %s -f %s -%s"
			       consult-cscope-program consult-cscope-args
			       db-file type)))
		 (`(,arg . ,opts) (consult--command-split input))
		 (`(,re . ,hl) (consult--compile-regexp arg 'basic t)))
      (when re (cons (append cmd re opts) hl)))))

(defun consult--cscope (prompt make-builder dir type initial)
  "Run asynchronous cscope.
MAKE-BUILDER is the function that returns the command line
builder function.  DIR is a directory to find cscope database.
PROMPT is the prompt string.  TYPE is type of cscope find.
INITIAL is initial input."
  (pcase-let* ((`(,prompt ,paths ,dir) (consult--directory-prompt prompt dir))
               (default-directory dir)
	       (db-dir (locate-dominating-file (or dir default-directory) consult-cscope-database))
	       (db-file (and db-dir (expand-file-name consult-cscope-database db-dir)))
               (builder (funcall make-builder db-file type)))
    (setq consult-cscope-marker (point-marker))
    (if db-file
	(consult--read
	 (consult--process-collection builder
	   :transform (consult--cscope-format builder)
	   :file-handler t)
	 :prompt prompt
	 :lookup #'consult--lookup-member
	 :state (consult--cscope-state)
	 :initial (or initial (thing-at-point 'symbol))
	 :add-history (thing-at-point 'symbol)
	 :require-match t
	 :category 'consult-cscope
	 :group #'consult--prefix-group
	 :history '(:input consult-cscope-history)
	 :sort nil)
      (user-error "Cscope database file `%s' not found" consult-cscope-database))
    (setq consult-cscope-marker nil)))

;;;###autoload
(defun consult-cscope-symbol (&optional dir initial)
  "Find this symbol with `cscope'."
  (interactive "P")
  (consult--cscope "Find this symbol"
		   #'consult--cscope-make-builder dir "0" initial))

;;;###autoload
(defun consult-cscope-definition (&optional dir initial)
  "Find this global definition with `cscope'."
  (interactive "P")
  (consult--cscope "Find this global definition"
		   #'consult--cscope-make-builder dir "1" initial))

;;;###autoload
(defun consult-cscope-calledby (&optional dir initial)
  "Find functions called by this function with `cscope'."
  (interactive "P")
  (consult--cscope "Find functions called by this function"
		   #'consult--cscope-make-builder dir "2" initial))

;;;###autoload
(defun consult-cscope-calling (&optional dir initial)
  "Find functions calling this function with `cscope'."
  (interactive "P")
  (consult--cscope "Find functions calling this function"
		   #'consult--cscope-make-builder dir "3" initial))

;;;###autoload
(defun consult-cscope-text (&optional dir initial)
  "Find this text string with `cscope'."
  (interactive "P")
  (consult--cscope "Find this text string"
		   #'consult--cscope-make-builder dir "4" initial))

;;;###autoload
(defun consult-cscope-egrep (&optional dir initial)
  "Find this egrep pattern with `cscope'."
  (interactive "P")
  (consult--cscope "Find this egrep pattern"
		   #'consult--cscope-make-builder dir "6" initial))

;;;###autoload
(defun consult-cscope-file (&optional dir initial)
  "Find this file with `cscope'."
  (interactive "P")
  (consult--cscope "Find this file"
		   #'consult--cscope-make-builder dir "7" initial))

;;;###autoload
(defun consult-cscope-including (&optional dir initial)
  "Find files including this file with `cscope'."
  (interactive "P")
  (consult--cscope "Find files including this file"
		   #'consult--cscope-make-builder dir "8" initial))

;;;###autoload
(defun consult-cscope-pop ()
  "Pop back to where `cscope' was last invoked."
  (interactive)
  (if (ring-empty-p consult-cscope-marker-ring)
      (error "There is no marked buffers in the consult-cscope-marker-ring yet"))
  (let ((marker (ring-remove consult-cscope-marker-ring 0)))
    (set-buffer (or (marker-buffer marker)
                    (error "The marked buffer has been deleted")))
    (goto-char marker)
    (switch-to-buffer (marker-buffer marker))
    (set-marker marker nil nil)))

(with-eval-after-load 'embark
  (defun embark-consult-goto-cscope (target)
    "Jump to consult location TARGET."
    (when consult-cscope-marker
      (ring-insert consult-cscope-marker-ring consult-cscope-marker)
      (setq consult-cscope-marker nil))
    (consult--jump (consult--cscope-position target))
    (pulse-momentary-highlight-one-line (point)))

  (setf (alist-get 'consult-cscope embark-default-action-overrides)
        #'embark-consult-goto-cscope))

;;;###autoload
(define-minor-mode consult-cscope-mode ()
  "Enable for consult-cscope"
  :group      'consult-cscope
  :init-value nil
  :global     nil
  :keymap     consult-cscope-mode-map
  :lighter    consult-cscope-mode-name
  (if consult-cscope-mode
      (run-hooks 'consult-cscope-mode-hook)))

(provide 'consult-cscope)

;;; consult-cscope.el ends here
