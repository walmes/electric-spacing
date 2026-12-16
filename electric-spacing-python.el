;;; electric-spacing-python.el --- Electric spacing rules for Python  -*- lexical-binding: t; -*-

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

;; Spacing rules for Python code (`python-mode' and `python-ts-mode').
;; See `electric-spacing.el' for the minor mode itself.  This file is
;; loaded automatically when the mode is turned on in a Python buffer.

;;; Code:

(require 'electric-spacing)

(defvar electric-spacing-python-rules
  '((?= . electric-spacing-python-=)
    (?| . electric-spacing-self-insert-command)
    (?& . electric-spacing-self-insert-command)
    (?! . electric-spacing-python-!)
    (?+ . electric-spacing-python-+)
    (?- . electric-spacing-python--)
    (?* . electric-spacing-python-*)
    (?/ . electric-spacing-python-/)
    (?< . electric-spacing-python-<)
    (?> . electric-spacing-python->)
    (?% . electric-spacing-python-%)
    (?. . electric-spacing-python-.)
    (?, . electric-spacing-python-\,)
    (?: . electric-spacing-python-:))
  "Electric spacing rules for Python.  See `electric-spacing-rules'.")

(defconst electric-spacing-python--unpacking-regexp
  "\\(?:^\\|[([{,]\\)\\s-*"
  "Regexp matching the text before a `*', `**' or `/' that is not an
operator: the start of the line, an opening bracket or a comma, as in
`f(*args, **kw)', `def f(a, *, b)' or `def f(a, /)'.")

;;----------------------------------------------------------------------
;; Arithmetic operators.

(defun electric-spacing-python-* ()
  "Insert `*' in Python code."
  ;; ,----[ cases ]
  ;; | a * b
  ;; | "string" * 10
  ;; | a**b
  ;; | f(*args, **kwargs)
  ;; | def f(a, *, b)
  ;; | [*a, *b]
  ;; `----
  (cond ((electric-spacing-looking-back
          (concat electric-spacing-python--unpacking-regexp "\\*?"))
         (insert "*"))
        ((electric-spacing-replace-back "\\s-*\\* *" "**" 'middle))
        (t
         (electric-spacing-insert "*"))))

(defun electric-spacing-python-/ ()
  "Insert `/' in Python code."
  ;; ,----[ cases ]
  ;; | a / b
  ;; | a // b
  ;; | a //= b
  ;; | def f(a, /)
  ;; `----
  (cond ((electric-spacing-looking-back electric-spacing-python--unpacking-regexp)
         (insert "/"))
        ((electric-spacing-replace-back "\\s-*/ *" "//"))
        (t
         (electric-spacing-insert "/"))))

(defun electric-spacing-python-+ ()
  "Insert `+' in Python code."
  ;; ,----[ cases ]
  ;; | a + b
  ;; | 10e+5
  ;; | 10E+5
  ;; `----
  (cond ((electric-spacing-looking-back "[([{/^] *")
         (insert "+"))
        ((electric-spacing-looking-back "[0-9.]+[eE] *")
         (insert "+"))
        ((electric-spacing-looking-back "^\\s-*")
         (insert "+"))
        (t
         (electric-spacing-insert "+"))))

(defun electric-spacing-python-- ()
  "Insert `-' in Python code."
  ;; ,----[ cases ]
  ;; | a - b
  ;; | a = -9
  ;; | f(-1), x[-1], x[1:-1], {'a': -1}
  ;; | (1, -2)
  ;; | return -1
  ;; | 1e-10
  ;; `----
  (cond ((electric-spacing-looking-back "[0-9.]+[eE]")
         (insert "-"))
        ;; Unary minus right after a bracket or a colon: no space.
        ((electric-spacing-looking-back "\\(?:^\\|[([{:]\\)\\s-*")
         (insert "-"))
        ;; Unary minus after an operator, a comma or a keyword.
        ((electric-spacing-looking-back
          (concat "\\(?:[-=<>!*+/%&|^~,]\\|\\_<"
                  (regexp-opt '("return" "and" "or" "not" "in" "is" "if"
                                "elif" "else" "lambda" "yield" "assert"))
                  "\\_>\\)\\s-*"))
         (electric-spacing-insert "-" 'before))
        (t
         (electric-spacing-insert "-"))))

;;----------------------------------------------------------------------
;; Relational operators.

(defun electric-spacing-python-> ()
  "Insert `>' in Python code."
  ;; ,----[ cases ]
  ;; | 5 > 7
  ;; | 5 >= 7
  ;; | def f() -> int:
  ;; `----
  (cond ((looking-at " *=")
         (electric-spacing-insert ">" 'before))
        ((and (electric-spacing-just-inserted-p ?-)
              (electric-spacing-replace-back "\\s-*- *" "->")))
        (t
         (electric-spacing-insert ">"))))

(defun electric-spacing-python-< ()
  "Insert `<' in Python code."
  ;; ,----[ cases ]
  ;; | 5 < 7
  ;; | 5 <= 7
  ;; `----
  (if (looking-at " *=")
      (electric-spacing-insert "<" 'before)
    (electric-spacing-insert "<")))

;;----------------------------------------------------------------------
;; Assignment and comparison.

(defun electric-spacing-python-= ()
  "Insert `=' in Python code."
  ;; ,----[ cases ]
  ;; | a = b
  ;; | a == b, a != b, a <= b
  ;; | a += 1, a //= 2
  ;; | (n := 10)          <- walrus, typed as `n:='
  ;; `----
  (unless (and (electric-spacing-looking-back "[^: ]:")
               (electric-spacing-replace-back "\\s-*:" ":="))
    (electric-spacing-insert "=")))

(defun electric-spacing-python-! ()
  "Insert `!' in Python code, which only occurs in `!='."
  (electric-spacing-insert "!" 'before))

;;----------------------------------------------------------------------
;; Other operators.

(defun electric-spacing-python--enclosing-paren ()
  "Return the innermost opening bracket around point, or nil."
  (let ((pos (nth 1 (syntax-ppss))))
    (and pos (char-after pos))))

(defun electric-spacing-python-: ()
  "Insert `:' in Python code."
  ;; ,----[ cases ]
  ;; | {'a': 1}
  ;; | lambda x: x + 1
  ;; | x[1:2]             <- slices: no space
  ;; | if x:              <- end of a statement: no space
  ;; `----
  (if (or (eq (electric-spacing-python--enclosing-paren) ?{)
          (and (electric-spacing-looking-back "\\_<lambda\\_>[^:]*")
               (not (eq (electric-spacing-python--enclosing-paren) ?\[))))
      (electric-spacing-insert ":" 'after)
    (insert ":")))

(defun electric-spacing-python-% ()
  "Insert `%' in Python code."
  ;; ,----[ cases ]
  ;; | a % b
  ;; | "%0.2f" % 3.1415
  ;; `----
  (if (electric-spacing-looking-back "% *")
      (electric-spacing-insert "%" 'after)
    (electric-spacing-insert "%")))

(defun electric-spacing-python-. ()
  "Insert `.' in Python code."
  ;; ,----[ cases ]
  ;; | pd.read_csv()
  ;; | 3.14
  ;; | 2 + .5
  ;; | x = .5
  ;; | (.9, .5)
  ;; | [.9, .5]
  ;; `----
  (cond ((and electric-spacing-double-space-docs
              (electric-spacing-document?))
         (electric-spacing-insert "." 'after)
         (insert " "))
        ((or (electric-spacing-looking-back "[0-9([.] *")
             (electric-spacing-looking-back "[A-Za-z]"))
         (insert "."))
        ((electric-spacing-looking-back "[,*+=-] *")
         (electric-spacing-insert "." 'before))
        (t
         (insert "."))))

(defun electric-spacing-python-\, ()
  "Insert `,' in Python code."
  ;; ,----[ cases ]
  ;; | (1, 2, 3)
  ;; | [1, 2, 3]
  ;; | ([1, 2, 3], [123, 234, 345])
  ;; `----
  (electric-spacing-insert "," 'after))

(provide 'electric-spacing-python)

;;; electric-spacing-python.el ends here
