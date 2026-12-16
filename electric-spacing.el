;;; electric-spacing.el --- Insert operators with surrounding spaces smartly  -*- lexical-binding: t; -*-

;; Copyright (C) 2004, 2005, 2007-2016 Free Software Foundation, Inc.

;; Author: William Xu <william.xwl@gmail.com>
;; Maintainer: Walmes Zeviani
;; Version: 6.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: convenience, languages
;; URL: https://github.com/walmes/electric-spacing

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin St, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:

;; Electric Spacing is a minor mode that inserts spaces around
;; operators while you type.  For example, typing
;;
;;     a=10*5+2
;;
;; results in
;;
;;     a = 10 * 5 + 2
;;
;; This file is the engine: the minor mode, the insertion helpers and
;; the choice of the rules for the current major mode.  The rules of
;; each language live in their own file:
;;
;;   - `electric-spacing-r.el'      for R (ESS);
;;   - `electric-spacing-python.el' for Python.
;;
;; The language file is loaded on demand, when the mode is turned on in
;; a buffer of that language (see `electric-spacing-languages').
;;
;; How it works: after a character is self-inserted, the function
;; `electric-spacing-post-self-insert-function' looks the character up
;; in `electric-spacing-rules'.  If there is a rule for it, the
;; character is deleted and the rule function inserts it again, now
;; with the spaces it decides on.
;;
;; Type `M-x electric-spacing-mode' to toggle the mode, or add it to a
;; major mode hook, e.g.:
;;
;;     (add-hook 'ess-r-mode-hook #'electric-spacing-mode)
;;     (add-hook 'python-base-mode-hook #'electric-spacing-mode)

;;; Acknowledgements:

;; Nikolaj Schumacher <n_schumacher@web.de>, for suggesting
;; reimplementing as a minor mode and providing an initial patch for
;; that.
;;
;; Walmes Zeviani adapted the package to R (ESS) and Python.

;;; Code:

(require 'electric)
(require 'seq)

;;----------------------------------------------------------------------
;; Options.

(defgroup electric-spacing nil
  "Insert operators with surrounding spaces."
  :group 'electricity
  :prefix "electric-spacing-")

(defcustom electric-spacing-docs t
  "If non-nil, leave strings and comments alone.
When this is non-nil (the default), no spacing rule runs while point
is inside a string or a comment, so what you type there is kept as
is.  When nil, the rules run everywhere."
  :type 'boolean
  :group 'electric-spacing)

(defcustom electric-spacing-absorb-space t
  "If non-nil, ignore a space typed right after a spaced operator.
Typing `a = b' by hand then gives `a = b' instead of `a =  b'.  Only
the first space typed immediately after the operator is ignored, so
more spaces can still be added on purpose, e.g. to align code.  The
same applies after the `, ' inserted by ESS's `ess-smart-comma'."
  :type 'boolean
  :group 'electric-spacing)

(defcustom electric-spacing-double-space-docs t
  "Enable double spacing of . in document lines - e,g, type '.' => get '.  '."
  :type 'boolean
  :group 'electric-spacing)

(defcustom electric-spacing-languages
  '((ess-mode         electric-spacing-r      electric-spacing-r-rules)
    (python-base-mode electric-spacing-python electric-spacing-python-rules)
    (python-mode      electric-spacing-python electric-spacing-python-rules))
  "Languages supported by `electric-spacing-mode'.
Each element is (MAJOR-MODE FEATURE RULES).  When the mode is turned
on in a buffer whose major mode is MAJOR-MODE or derives from it,
FEATURE is required and the value of the variable RULES becomes the
buffer's `electric-spacing-rules'.  The first matching element wins."
  :type '(repeat (list (symbol :tag "Major mode")
                       (symbol :tag "Feature")
                       (symbol :tag "Rules variable")))
  :group 'electric-spacing)

;;----------------------------------------------------------------------
;; Minor mode.

(defvar-local electric-spacing-rules nil
  "Alist of (CHAR . FUNCTION) used in the current buffer.
After CHAR is self-inserted, it is deleted and FUNCTION is called
with no arguments to insert it again with the proper spacing.  Set
by `electric-spacing-mode' from `electric-spacing-languages'.")

(defun electric-spacing--language-rules ()
  "Return the rules for the current major mode, loading them if needed.
Return nil if the major mode is not in `electric-spacing-languages'."
  (let ((entry (seq-find (lambda (lang) (derived-mode-p (car lang)))
                         electric-spacing-languages)))
    (when entry
      (require (nth 1 entry))
      (symbol-value (nth 2 entry)))))

;;;###autoload
(define-minor-mode electric-spacing-mode
  "Toggle automatic surrounding space insertion (Electric Spacing mode).

This is a local minor mode.  When enabled, typing an operator
automatically inserts surrounding spaces, e.g., `=' becomes ` = '
and `+=' becomes ` += '.  The rules depend on the major mode; see
`electric-spacing-languages'."
  :global nil
  :group 'electric-spacing
  :lighter " _+_"
  (if electric-spacing-mode
      (progn
        (setq electric-spacing-rules (electric-spacing--language-rules))
        (unless electric-spacing-rules
          (message "electric-spacing: no rules for `%s'" major-mode))
        (add-hook 'post-self-insert-hook
                  #'electric-spacing-post-self-insert-function nil t))
    (remove-hook 'post-self-insert-hook
                 #'electric-spacing-post-self-insert-function t)))

(defun electric-spacing--after-char-pos ()
  "Return the position just after the character last self-inserted."
  (if (fboundp 'electric--after-char-pos)
      (electric--after-char-pos)
    (point)))

(defvar-local electric-spacing--last-rule nil
  "Where the last rule left point, as (CHAR . POSITION), or nil.
CHAR is the character whose rule ran.  Reset to nil when any other
character is self-inserted.  See `electric-spacing-just-inserted-p'.")

(defun electric-spacing--redundant-space-p ()
  "Return non-nil if the space just typed doubles an inserted one.
That is, the previous command inserted an operator followed by a
space (by a rule of this mode, or by `ess-smart-comma') and point has
not moved since.  See `electric-spacing-absorb-space'."
  (and electric-spacing-absorb-space
       (eq last-command-event ?\s)
       (eq (char-before) ?\s)
       (eq (char-before (1- (point))) ?\s)
       (or (and electric-spacing--last-rule
                (eq (cdr electric-spacing--last-rule) (1- (point)))
                (eq last-command this-command))
           (and (eq last-command 'ess-smart-comma)
                (eq (char-before (- (point) 2)) ?,)))))

(defun electric-spacing-post-self-insert-function ()
  "Apply the rule of the character just typed, if there is one.
Meant for `post-self-insert-hook'."
  (when (electric-spacing--redundant-space-p)
    (delete-char -1))
  (let ((rule (and (electric-spacing-should-run?)
                   (cdr (assq last-command-event electric-spacing-rules)))))
    (if (not rule)
        (setq electric-spacing--last-rule nil)
      (goto-char (electric-spacing--after-char-pos))
      (delete-char -1)
      (funcall rule)
      (setq electric-spacing--last-rule
            (cons last-command-event (point))))))

;;----------------------------------------------------------------------
;; Helpers for the rule functions.

(defun electric-spacing-document? ()
  "Return non-nil if point is inside a string or a comment."
  (nth 8 (syntax-ppss)))

(defun electric-spacing-should-run? ()
  "Return non-nil if the spacing rules should run at point."
  (or (not electric-spacing-docs)
      (not (electric-spacing-document?))))

(defun electric-spacing-looking-back (regexp)
  "Return non-nil if the text before point on this line matches REGEXP.
Like `looking-back', but never looks past the start of the line, so
it stays fast in large buffers."
  (looking-back regexp (line-beginning-position)))

(defun electric-spacing-just-inserted-p (char)
  "Return non-nil if CHAR was the key typed just before this one.
True when the previous command was also a self-insertion, it ran the
rule of CHAR, and point is still where that rule left it.  Rules use
this to join two keys into one operator, e.g. `<' then `-' into `<-',
without confusing it with `< -' typed with a space in between."
  (and electric-spacing--last-rule
       (eq (car electric-spacing--last-rule) char)
       (eq (cdr electric-spacing--last-rule) (point))
       (eq last-command this-command)))

(defun electric-spacing-replace-back (regexp op &optional only-where)
  "Replace the text before point matching REGEXP with operator OP.
The match is searched on the current line only and must end at
point.  OP is inserted by `electric-spacing-insert' with ONLY-WHERE.
Return non-nil if there was a match."
  (when (looking-back regexp (line-beginning-position) t)
    (delete-region (match-beginning 0) (point))
    (electric-spacing-insert op only-where)
    t))

(defun electric-spacing-operators-regexp ()
  "Return a regexp matching any character that has a rule."
  (regexp-opt (mapcar (lambda (rule) (char-to-string (car rule)))
                      electric-spacing-rules)))

(defun electric-spacing-self-insert-command ()
  "Insert the character just typed with surrounding spaces."
  (electric-spacing-insert (string last-command-event)))

(defun electric-spacing-insert (op &optional only-where)
  "Delete the spaces around point and insert OP with new spaces.
See `electric-spacing-insert-1' for ONLY-WHERE."
  (delete-horizontal-space)
  (electric-spacing-insert-1 op only-where))

(defun electric-spacing-insert-1 (op &optional only-where)
  "Insert operator OP with surrounding spaces.
For example, `=' becomes ` = ', `+=' becomes ` += '.  ONLY-WHERE
controls where the spaces go:
  - `before': insert a space before OP only;
  - `after':  insert a space after OP only;
  - `both':   insert a space before and after OP;
  - `middle': insert no space at all;
  - nil:      insert a space after OP, and one before it unless OP
              follows another operator (so `=' after `<' gives `<=')
              or starts the line."
  (pcase only-where
    ('before (insert " " op))
    ('middle (insert op))
    ('after  (insert op " "))
    ('both   (insert " " op " "))
    (_
     (let ((begin? (bolp)))
       (unless (or begin?
                   (looking-back (electric-spacing-operators-regexp)
                                 (line-beginning-position)))
         (insert " "))
       (insert op " ")
       (when begin?
         (indent-according-to-mode))))))

(provide 'electric-spacing)

;;; electric-spacing.el ends here
