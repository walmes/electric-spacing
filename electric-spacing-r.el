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

;;; Code:

(require 'electric-spacing)

(declare-function ess-indent-or-complete "ess-mode")

(defvar electric-spacing-r-rules
  '((?= . electric-spacing-self-insert-command)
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
;; Arithmetic operators.

(defun electric-spacing-r-* ()
  "Insert `*' in R code."
  ;; ,----[ cases ]
  ;; | a * b
  ;; | a %*% b
  ;; | a**b = a %*% b
  ;; | y ~ a + . * b
  ;; `----
  (cond ((looking-back "% *" (line-beginning-position))
         (electric-spacing-insert "*" 'middle))
        ((looking-back " \\* *" (line-beginning-position))
         (fixup-whitespace)
         (delete-char -1)
         (fixup-whitespace)
         (insert " %*% "))
        ((looking-back "[~.] *" (line-beginning-position))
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
  (cond ((looking-back "[~.] *" (line-beginning-position))
         (electric-spacing-insert "+" 'both))
        ((looking-back "[([{/^] *" (line-beginning-position))
         (insert "+"))
        ((looking-back "[0-9.]+[eE] *" (line-beginning-position))
         (insert "+"))
        ((looking-back "^\\s-*" (line-beginning-position))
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
  ;; | 10e-5
  ;; | 10E-5
  ;; | 10^-5
  ;; | 10/-5
  ;; |    -5
  ;; |    -.5
  ;; `----
  (cond ((or (looking-back "[=~,*+<>&|.] *" (line-beginning-position))
             (looking-back "<- *" (line-beginning-position)))
         (electric-spacing-insert "-" 'before))
        ((looking-back "[([{/^] *" (line-beginning-position))
         (insert "-"))
        ((looking-back "[0-9.]+[eE]" (line-beginning-position))
         (insert "-"))
        ((looking-back "^\\s-*" (line-beginning-position))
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
  ;; | iris >> = iris %>%
  ;; |     filter(...)
  ;; `----
  (cond ((looking-at " *=")
         (electric-spacing-insert ">" 'before))
        ((looking-back " > *" (line-beginning-position))
         (fixup-whitespace)
         (delete-char -1)
         (fixup-whitespace)
         (insert " %>%\n")
         (ess-indent-or-complete))
        (t
         (electric-spacing-insert ">"))))

(defun electric-spacing-r-< ()
  "Insert `<' in R code."
  ;; ,----[ cases ]
  ;; | 5 < 7
  ;; | 5 <= 7
  ;; | x << 10 = x <<- 10
  ;; `----
  (cond ((looking-at " *=")
         (electric-spacing-insert "<" 'before))
        ((looking-back " < *" (line-beginning-position))
         (fixup-whitespace)
         (delete-char -1)
         (fixup-whitespace)
         (insert " <<- "))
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
  (cond ((looking-back "[{([] *" (line-beginning-position))
         (insert "!"))
        ((looking-back "[[:alnum:],=|&*+-] *" (line-beginning-position))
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
  ;; | sprintf("%d %d\n", a, b)
  ;; `----
  (cond ((looking-back "[%][[:alnum:]$!?<>=_*+/.-]+ *" (line-beginning-position))
         (save-excursion
           (search-backward "%")
           (fixup-whitespace))
         (electric-spacing-insert "%" 'after))
        ((looking-back "% *" (line-beginning-position))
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
  (cond ((looking-back "\\(<-\\|[=,.]\\) *" (line-beginning-position))
         (electric-spacing-insert "~" 'before))
        ((looking-back "( *" (line-beginning-position))
         (insert "~"))
        ((looking-back "^\\s-*" (line-beginning-position))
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
  (cond ((and electric-spacing-double-space-docs
              (electric-spacing-document?))
         (electric-spacing-insert "." 'after)
         (insert " "))
        ((or (looking-back "[0-9({[.] *" (line-beginning-position))
             (looking-back "[A-Za-z]" (line-beginning-position)))
         (insert "."))
        ((looking-back "[,*+=~-] *" (line-beginning-position))
         (electric-spacing-insert "." 'before))
        (t
         (insert "."))))

(defun electric-spacing-r-/ ()
  "Insert `/' in R code."
  ;; ,----[ cases ]
  ;; | 5/3
  ;; | 5 // 3 = 5 %/% 3
  ;; `----
  (cond ((looking-back "/ *" (line-beginning-position))
         (fixup-whitespace)
         (delete-char -1)
         (electric-spacing-insert "%/%" 'both))
        (t
         (electric-spacing-insert "/" 'middle))))

(defun electric-spacing-r-{ ()
  "Insert `{' in R code."
  ;; ,----[ cases ]
  ;; | for (i in 1:10) { ...
  ;; | function(x) { ...
  ;; | repeat { ...
  ;; | else { ...
  ;; `----
  (if (or (looking-back "[^[:alnum:]_.]\\(repeat\\|else\\) *" (line-beginning-position))
          (looking-back ") *" (line-beginning-position)))
      (electric-spacing-insert "{" 'before)
    (insert "{")))

(defun electric-spacing-r-\( ()
  "Insert `(' in R code."
  ;; ,----[ cases ]
  ;; | for (i in 1:10) { ...
  ;; | if (x == 2) { ...
  ;; | while (x < 10) { ...
  ;; `----
  (if (looking-back "[^[:alnum:]_.]\\(for\\|if\\|while\\) *" (line-beginning-position))
      (electric-spacing-insert "(" 'before)
    (insert "(")))

(provide 'electric-spacing-r)

;;; electric-spacing-r.el ends here
