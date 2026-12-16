;;; electric-spacing-r.el --- Electric spacing rules for R  -*- lexical-binding: t; -*-

;; Copyright (C) 2004, 2005, 2007-2016 Free Software Foundation, Inc.

;; Author: William Xu <william.xwl@gmail.com>
;;         Walmes Zeviani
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

;; Spacing rules for R code in ESS buffers.  See `electric-spacing.el'
;; for the minor mode itself.  Requiring this file also loads the
;; engine, so a setup like
;;
;;     (require 'electric-spacing-r)
;;     (add-hook 'ess-mode-hook #'electric-spacing-mode)
;;
;; keeps working.
;;
;; The style follows the tidyverse guide: spaces around assignments,
;; comparisons, arithmetic (but not `^'), formulas and %op% operators;
;; no spaces around `:', `::', `$', `@' and `^'.
;;
;; Notes on how the rules work:
;;
;; - ESS gives `%' the syntax of a string delimiter, so between the
;;   opening and the closing `%' of an %op% the buffer is "inside a
;;   string" and no rule runs.  That is why `%in%', `%>%' or `%T>%'
;;   are typed without interference; the rule of the closing `%' then
;;   joins the name and adds the spaces.
;;
;; - The comma is not handled here: ESS's `ess-smart-comma' (with
;;   `ess-smart-operators' non-nil) already inserts `, '.
;;
;; - Some doubled operators are shortcuts, e.g. `**' gives `%*%'.  See
;;   `electric-spacing-r-shortcuts'.
;;
;; - Two-key operators (`<-', `->', `|>', `:=') are joined only when the
;;   second key is typed right after the first one; see
;;   `electric-spacing-just-inserted-p'.

;;; Code:

(require 'electric-spacing)

(defgroup electric-spacing-r nil
  "Electric spacing rules for R."
  :group 'electric-spacing
  :prefix "electric-spacing-r-")

(defcustom electric-spacing-r-shortcuts
  '(matrix-product integer-division pipe superassign)
  "Shortcuts typed as a doubled operator in R.
Each symbol in the list turns one shortcut on:
  - `matrix-product':   `**' gives ` %*% ';
  - `integer-division': `//' gives ` %/% ';
  - `pipe':             `>>' gives the pipe in `electric-spacing-r-pipe';
  - `superassign':      `<<' gives ` <<- '.
With a shortcut off, the doubled operator is inserted as typed."
  :type '(set (const :tag "** gives %*%" matrix-product)
              (const :tag "// gives %/%" integer-division)
              (const :tag ">> gives the pipe" pipe)
              (const :tag "<< gives <<-" superassign))
  :group 'electric-spacing-r)

(defcustom electric-spacing-r-pipe "%>%"
  "Pipe inserted by the `>>' shortcut.  See `electric-spacing-r-shortcuts'."
  :type '(choice (const :tag "magrittr %>%" "%>%")
                 (const :tag "native |>" "|>")
                 (string :tag "Other"))
  :group 'electric-spacing-r)

(defcustom electric-spacing-r-pipe-newline t
  "If non-nil, the `>>' shortcut also breaks the line after the pipe."
  :type 'boolean
  :group 'electric-spacing-r)

(defun electric-spacing-r--shortcut-p (shortcut)
  "Return non-nil if SHORTCUT is in `electric-spacing-r-shortcuts'."
  (memq shortcut electric-spacing-r-shortcuts))

(defvar electric-spacing-r-rules
  '((?= . electric-spacing-r-=)
    (?| . electric-spacing-self-insert-command)
    (?& . electric-spacing-self-insert-command)
    (?+ . electric-spacing-r-+)
    (?- . electric-spacing-r--)
    (?* . electric-spacing-r-*)
    (?< . electric-spacing-r-<)
    (?> . electric-spacing-r->)
    (?! . electric-spacing-r-!)
    (?% . electric-spacing-r-%)
    (?~ . electric-spacing-r-~)
    (?. . electric-spacing-r-.)
    (?/ . electric-spacing-r-/)
    (?{ . electric-spacing-r-{)
    (?\( . electric-spacing-r-\())
  "Electric spacing rules for R.  See `electric-spacing-rules'.")

;;----------------------------------------------------------------------
;; Assignment and arithmetic operators.

(defun electric-spacing-r-= ()
  "Insert `=' in R code."
  ;; ,----[ cases ]
  ;; | a = b
  ;; | a == b
  ;; | a <= b, a >= b, a != b
  ;; | dt[, x := 1]       <- data.table / rlang
  ;; `----
  (unless (and (electric-spacing-looking-back "\\(?:^\\|[^:]\\):\\s-*")
               (electric-spacing-replace-back "\\s-*:\\s-*" ":="))
    (electric-spacing-insert "=")))

(defun electric-spacing-r-* ()
  "Insert `*' in R code."
  ;; ,----[ cases ]
  ;; | a * b
  ;; | a ** b = a %*% b    <- see `electric-spacing-r-shortcuts'
  ;; | y ~ a + . * b
  ;; `----
  (cond ((and (electric-spacing-r--shortcut-p 'matrix-product)
              (electric-spacing-replace-back "\\s-*\\* *" "%*%" 'both)))
        ((electric-spacing-looking-back "[~.] *")
         (electric-spacing-insert "*" 'both))
        (t
         (electric-spacing-insert "*"))))

(defun electric-spacing-r-+ ()
  "Insert `+' in R code."
  ;; ,----[ cases ]
  ;; | a + b
  ;; | y ~ a + b
  ;; | y ~ . + b
  ;; | 10e+5
  ;; | 10E+5
  ;; `----
  (cond ((electric-spacing-looking-back "[~.] *")
         (electric-spacing-insert "+" 'both))
        ((electric-spacing-looking-back "[([{/^] *")
         (insert "+"))
        ((electric-spacing-looking-back "[0-9.]+[eE] *")
         (insert "+"))
        ((electric-spacing-looking-back "^\\s-*")
         (insert "+"))
        (t
         (electric-spacing-insert "+"))))

(defun electric-spacing-r-- ()
  "Insert `-' in R code."
  ;; ,----[ cases ]
  ;; | a - b
  ;; | a * (-b)
  ;; | a * -b
  ;; | a + -b
  ;; | a & -5 > b
  ;; | a | -5 > b
  ;; | a < -5
  ;; | a > -5
  ;; | y ~ -1+x
  ;; | y ~ . - x
  ;; | a = -5
  ;; | a <- -5
  ;; | a[-b, -x]
  ;; | c(1, -2)
  ;; | x %in% -1
  ;; | 10e-5
  ;; | 10E-5
  ;; | 10^-5
  ;; | 10/-5
  ;; |    -5
  ;; |    -.5
  ;; | x <- 5       <- typed as `x<-5'
  ;; | x <<- 5      <- typed as `x<<-5'
  ;; | x < -5       <- typed as `x< -5' (comparison)
  ;; `----
  (cond ((and (electric-spacing-just-inserted-p ?<)
              (electric-spacing-looking-back "<<- *"))
         ;; The `<<' shortcut already gave `<<-': drop this `-'.
         nil)
        ((electric-spacing-just-inserted-p ?<)
         ;; `<' immediately followed by `-' is an assignment.
         (if (electric-spacing-looking-back "<< *")
             (electric-spacing-replace-back "\\s-*<< *" "<<-")
           (electric-spacing-replace-back "\\s-*< *" "<-")))
        ((or (electric-spacing-looking-back "[=~,*+<>&|.%] *")
             (electric-spacing-looking-back "<- *"))
         (electric-spacing-insert "-" 'before))
        ((electric-spacing-looking-back "[([{/^] *")
         (insert "-"))
        ((electric-spacing-looking-back "[0-9.]+[eE]")
         (insert "-"))
        ((electric-spacing-looking-back "^\\s-*")
         (insert "-"))
        (t
         (electric-spacing-insert "-"))))

;;----------------------------------------------------------------------
;; Relational operators.

(defun electric-spacing-r-> ()
  "Insert `>' in R code."
  ;; ,----[ cases ]
  ;; | 5 > 7
  ;; | 5 >= 7
  ;; | 5 -> x
  ;; | 5 ->> x
  ;; | x |> f()
  ;; | iris >> = iris %>%    <- see `electric-spacing-r-shortcuts'
  ;; |     filter(...)
  ;; `----
  (cond ((looking-at " *=")
         (electric-spacing-insert ">" 'before))
        ((and (electric-spacing-just-inserted-p ?>)
              (electric-spacing-looking-back "-> *"))
         (electric-spacing-replace-back "\\s-*-> *" "->>"))
        ((electric-spacing-just-inserted-p ?-)
         ;; `-' immediately followed by `>' is a right assignment.
         (electric-spacing-replace-back "\\s-*- *" "->"))
        ((electric-spacing-just-inserted-p ?|)
         ;; The native pipe.
         (electric-spacing-replace-back "\\s-*| *" "|>"))
        ((and (electric-spacing-r--shortcut-p 'pipe)
              (electric-spacing-looking-back " > *"))
         (electric-spacing-replace-back "\\s-*> *" electric-spacing-r-pipe 'both)
         (when electric-spacing-r-pipe-newline
           (delete-horizontal-space)
           (newline-and-indent)))
        (t
         (electric-spacing-insert ">"))))

(defun electric-spacing-r-< ()
  "Insert `<' in R code."
  ;; ,----[ cases ]
  ;; | 5 < 7
  ;; | 5 <= 7
  ;; | x << 10 = x <<- 10  <- see `electric-spacing-r-shortcuts'
  ;; `----
  (cond ((looking-at " *=")
         (electric-spacing-insert "<" 'before))
        ((and (electric-spacing-r--shortcut-p 'superassign)
              (electric-spacing-replace-back "\\s-*< *" "<<-" 'both)))
        (t
         (electric-spacing-insert "<"))))

(defun electric-spacing-r-! ()
  "Insert `!' in R code."
  ;; ,----[ cases ]
  ;; | x <- !y
  ;; | x = !y
  ;; | x & !y
  ;; | x | !y
  ;; | a != b
  ;; | 2 != 4
  ;; | y[!a, !b]
  ;; | if (!x) ...
  ;; | if (a) { !b } ...
  ;; | x + !y
  ;; | x * !y
  ;; `----
  (cond ((electric-spacing-looking-back "[{([] *")
         (insert "!"))
        ((electric-spacing-looking-back "[[:alnum:],=|&*+-] *")
         (electric-spacing-insert "!" 'before))
        (t
         (insert "!"))))

;;----------------------------------------------------------------------
;; Other operators.

(defun electric-spacing-r-% ()
  "Insert `%' in R code."
  ;; ,----[ cases ]
  ;; | a %*% b
  ;; | a %/% b
  ;; | a %% b
  ;; | a %>% b
  ;; | a %o% b
  ;; | a %in% b
  ;; | a %||% b
  ;; | sprintf("%d %d\n", a, b)
  ;; `----
  ;; A closing `%' joins the name typed after the opening one (`a % in'
  ;; becomes `a %in% ').
  (cond ((electric-spacing-looking-back "[%][[:alnum:]$!?<>=_*+/.|&-]+ *")
         (save-excursion
           (search-backward "%")
           (fixup-whitespace))
         (electric-spacing-insert "%" 'after))
        ((electric-spacing-looking-back "% *")
         (fixup-whitespace)
         (delete-char -1)
         (electric-spacing-insert "%%" 'both))
        (t
         (electric-spacing-insert "%"))))

(defun electric-spacing-r-~ ()
  "Insert `~' in R code."
  ;; ,----[ cases ]
  ;; | a ~ b
  ;; | ~a + b
  ;; | x <- ~a + b
  ;; | x = ~a + b
  ;; | c(~a + b, ~x + y)
  ;; | update(model, . ~ .)
  ;; `----
  (cond ((electric-spacing-looking-back "\\(<-\\|[=,.]\\) *")
         (electric-spacing-insert "~" 'before))
        ((electric-spacing-looking-back "( *")
         (insert "~"))
        ((electric-spacing-looking-back "^\\s-*")
         (insert "~"))
        (t
         (electric-spacing-insert "~"))))

(defun electric-spacing-r-. ()
  "Insert `.' in R code."
  ;; ,----[ cases ]
  ;; | read.table()
  ;; | plot.default()
  ;; | 3.14
  ;; | 2 + .5
  ;; | x <- .5
  ;; | x = .5
  ;; | c(.9, .5)
  ;; | lm(y ~ .)
  ;; | update(model, . ~ . + I(x^2))
  ;; | function(x, ...)
  ;; | obj$.x
  ;; | obj@.x
  ;; | .Machine$double.xmin
  ;; | fun <- .Call(...)
  ;; `----
  (cond ((or (electric-spacing-looking-back "[0-9({[.] *")
             (electric-spacing-looking-back "[A-Za-z]"))
         (insert "."))
        ((electric-spacing-looking-back "[,*+=~-] *")
         (electric-spacing-insert "." 'before))
        (t
         (insert "."))))

(defun electric-spacing-r-/ ()
  "Insert `/' in R code."
  ;; ,----[ cases ]
  ;; | 5 / 3
  ;; | 10 / -5
  ;; | 5 // 3 = 5 %/% 3    <- see `electric-spacing-r-shortcuts'
  ;; `----
  (unless (and (electric-spacing-r--shortcut-p 'integer-division)
               (electric-spacing-replace-back "\\s-*/ *" "%/%" 'both))
    (electric-spacing-insert "/")))

(defun electric-spacing-r-{ ()
  "Insert `{' in R code."
  ;; ,----[ cases ]
  ;; | for (i in 1:10) { ...
  ;; | function(x) { ...
  ;; | repeat { ...
  ;; | } else { ...      <- typed as `}else{'
  ;; `----
  (electric-spacing-r--space-else)
  (if (or (electric-spacing-looking-back
           "\\(?:^\\|[^[:alnum:]_.]\\)\\(?:repeat\\|else\\) *")
          (electric-spacing-looking-back ") *"))
      (electric-spacing-insert "{" 'before)
    (insert "{")))

(defun electric-spacing-r-\( ()
  "Insert `(' in R code."
  ;; ,----[ cases ]
  ;; | for (i in 1:10) { ...
  ;; | if (x == 2) { ...
  ;; | while (x < 10) { ...
  ;; | } else if (x) {   <- typed as `}else if('
  ;; | iff(x)       <- not a keyword, no space
  ;; `----
  (electric-spacing-r--space-else)
  (if (electric-spacing-looking-back
       "\\(?:^\\|[^[:alnum:]_.]\\)\\(?:for\\|if\\|while\\) *")
      (electric-spacing-insert "(" 'before)
    (insert "(")))

(defun electric-spacing-r--space-else ()
  "Turn `}else' before point on this line into `} else'."
  (save-excursion
    (when (re-search-backward "}\\(else\\)\\_>" (line-beginning-position) t)
      (goto-char (match-beginning 1))
      (insert " "))))

(provide 'electric-spacing-r)

;;; electric-spacing-r.el ends here
