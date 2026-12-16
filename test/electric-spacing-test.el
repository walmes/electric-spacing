;;; electric-spacing-test.el --- Tests for electric-spacing  -*- lexical-binding: t; -*-

;;; Commentary:

;; Each test types a sequence of keys into a fresh buffer, the way the
;; command loop would (key lookup, `this-command', `last-command'), and
;; compares the resulting buffer text with the expected one.
;;
;; Run with `make test'.  The R tests need ESS in the `load-path' (see
;; the Makefile); without it they are skipped.

;;; Code:

(require 'ert)
(require 'electric-spacing-r)
(require 'ess-r-mode nil t)
(require 'python)

(defun es-test-type (keys)
  "Type the string KEYS in the current buffer, one key at a time."
  (let ((last-command nil))
    (dolist (c (string-to-list keys))
      (let* ((last-command-event c)
             (cmd (key-binding (vector c)))
             (this-command cmd))
        (command-execute cmd)
        (setq last-command this-command)))))

(defun es-test-result (lang keys)
  "Return the text obtained by typing KEYS in a LANG buffer.
LANG is `r' or `python'."
  (with-temp-buffer
    (pcase lang
      ('r (ess-r-mode)
          ;; ESS's own smart comma, as used together with this package.
          (setq-local ess-smart-operators t))
      ('python (let ((python-indent-guess-indent-offset nil))
                 (python-mode))))
    (electric-spacing-mode 1)
    (es-test-type keys)
    (buffer-substring-no-properties (point-min) (point-max))))

(defmacro es-deftest (name lang doc &rest cases)
  "Define test NAME typing each (KEYS EXPECTED) of CASES in LANG."
  (declare (indent 2) (doc-string 3))
  `(ert-deftest ,name ()
     ,doc
     ,@(when (eq lang 'r) '((skip-unless (featurep 'ess-r-mode))))
     ;; Collect every mismatch as (KEYS :got GOT :want EXPECTED), so a
     ;; failure reports all the broken cases at once.
     (should
      (equal nil
             (delq nil
                   (mapcar (lambda (case)
                             (let ((got (es-test-result ',lang (car case))))
                               (unless (equal got (cadr case))
                                 (list (car case) :got got :want (cadr case)))))
                           ',cases))))))

;;----------------------------------------------------------------------
;; R.

(es-deftest es-r-arithmetic r
  "Arithmetic operators."
  ("a=10*5+2"   "a = 10 * 5 + 2")
  ("2*pi"       "2 * pi")
  ("a*(b+c)"    "a * (b + c)")
  ("a^b"        "a^b")
  ("x*-1"       "x * -1")
  ("a=-1"       "a = -1")
  ("x[-1]"      "x[-1]")
  ("1e-5"       "1e-5")
  ("1E+5"       "1E+5")
  ("10^-5"      "10^-5")
  ("a/b"        "a / b")
  ("(a+b)/2"    "(a + b) / 2")
  ("10/-5"      "10 / -5")
  ("1/.5"       "1 / .5"))

(es-deftest es-r-relational r
  "Relational and logical operators."
  ("a==b"       "a == b")
  ("a!=b"       "a != b")
  ("a<=b"       "a <= b")
  ("a>=b"       "a >= b")
  ("a<b"        "a < b")
  ("a>b"        "a > b")
  ("a&&b"       "a && b")
  ("a||b"       "a || b")
  ("a&b"        "a & b")
  ("a|b"        "a | b")
  ("!x"         "!x")
  ("x=!y"       "x = !y")
  ("x[x>0&!is.na(x)]" "x[x > 0 & !is.na(x)]"))

(es-deftest es-r-formula r
  "Formulas."
  ("y~x+z"      "y ~ x + z")
  ("y~."        "y ~ .")
  ("y~x|g"      "y ~ x | g")
  ("y~x*z"      "y ~ x * z")
  ("y~x:z"      "y ~ x:z")
  ("y~-1+x"     "y ~ -1 + x")
  ("y~(x+z)^2"  "y ~ (x + z)^2")
  ("y~x-1"      "y ~ x - 1"))

(es-deftest es-r-percent r
  "%op% operators."
  ("a%in%b"     "a %in% b")
  ("a%%b"       "a %% b")
  ("a%*%b"      "a %*% b")
  ("a%/%b"      "a %/% b")
  ("a%>%b"      "a %>% b")
  ("a%<>%b"     "a %<>% b")
  ("a%$%b"      "a %$% b")
  ("a%notin%b"  "a %notin% b"))

(es-deftest es-r-percent-special r
  "%op% names with special characters and what follows them."
  ("a%||%b"     "a %||% b")
  ("a%T>%b"     "a %T>% b")
  ("a%+%b"      "a %+% b")
  ("a%<-%b"     "a %<-% b")
  ("x%in%-1"    "x %in% -1")
  ("x%in%!y"    "x %in% !y")
  ("sprintf(\"%d\",a%%2)" "sprintf(\"%d\", a %% 2)"))

(es-deftest es-r-keywords r
  "Space between control-flow keywords and parentheses."
  ("if(x)"         "if (x)")
  ("for(i in x)"   "for (i in x)")
  ("while(TRUE)"   "while (TRUE)")
  ("y=if(a)b"      "y = if (a)b")
  ("iff(x)"        "iff(x)")
  ("is.if(x)"      "is.if(x)")
  ("if(!x){y}"     "if (!x) {y}"))

(es-deftest es-r-assignment r
  "Assignment operators typed literally."
  ("x<-5"            "x <- 5")
  ("x<-c(1,2)"       "x <- c(1, 2)")
  ("f<-function(x)x" "f <- function(x)x")
  ("x<-.5"           "x <- .5")
  ("x<--1"           "x <- -1")
  ("x<-'a-b'"        "x <- 'a-b'")
  ("x<<-1"           "x <<- 1")
  ("x< -1"           "x < -1")
  ("x<=1"            "x <= 1")
  ("y=if(a)b"        "y = if (a)b")
  ("x->y"            "x -> y")
  ("x->>y"           "x ->> y"))

(es-deftest es-r-typed-spaces r
  "Spaces typed by hand around operators are not doubled."
  ("a = b"          "a = b")
  ("x <- 5"         "x <- 5")
  ("a + b * c"      "a + b * c")
  ("a %in% b"       "a %in% b")
  ("f(a, b)"        "f(a, b)")
  ("x =   1"        "x =   1")
  ;; The native pipe as inserted by a keyboard macro " |>".
  ("x |>f()"        "x |> f()"))

(es-deftest es-r-new-operators r
  "Operators added in version 6."
  ("dt[,x:=1]"          "dt[, x := 1]")
  ("a:=b"               "a := b")
  ("a := b"             "a := b")
  ("1:10"               "1:10")
  ("if(a){b}else{c}"    "if (a) {b} else {c}")
  ("if(a){b}else if(c){d}" "if (a) {b} else if (c) {d}")
  ("x|>f()"             "x |> f()")
  ("f(!!x)"             "f(!!x)")
  ("x<-!!y"             "x <- !!y")
  ("mutate(df,!!!args)" "mutate(df, !!!args)"))

(es-deftest es-r-shortcuts r
  "Shortcuts typed as a doubled operator."
  ("a**b"       "a %*% b")
  ("a//b"       "a %/% b")
  ("x<<1"       "x <<- 1")
  ("x>>f()"     "x %>%\n  f()"))

(ert-deftest es-r-shortcut-options ()
  "Shortcuts can be turned off and the pipe changed."
  (skip-unless (featurep 'ess-r-mode))
  (let ((electric-spacing-r-shortcuts nil))
    (should (equal (es-test-result 'r "a**b") "a ** b"))
    (should (equal (es-test-result 'r "a//b") "a // b"))
    (should (equal (es-test-result 'r "x<<-1") "x <<- 1")))
  (let ((electric-spacing-r-pipe "|>")
        (electric-spacing-r-pipe-newline nil))
    (should (equal (es-test-result 'r "x>>f()") "x |> f()"))))

(es-deftest es-r-untouched r
  "Things that must be left alone."
  ("1:10"       "1:10")
  ("pkg::fun"   "pkg::fun")
  ("pkg:::fun"  "pkg:::fun")
  ("x$a"        "x$a")
  ("x@a"        "x@a")
  ("x[[1]]"     "x[[1]]")
  ("?mean"      "?mean")
  ("\"a+b\""    "\"a+b\"")
  ("# a+b"      "# a+b")
  ("x|>f()"     "x |> f()"))

(es-deftest es-r-misc r
  "Commas (from ESS), dots and blocks."
  ("c(a=1,b=-2)"  "c(a = 1, b = -2)")
  ("f(x,...)"     "f(x, ...)")
  ("c(.9,.5)"     "c(.9, .5)")
  ("read.table()" "read.table()")
  ("for (i in 1:10){x}" "for (i in 1:10) {x}")
  ("function(x){x}" "function(x) {x}"))

;;----------------------------------------------------------------------
;; Python.

(es-deftest es-python-basic python
  "Python operators."
  ("a=1+2"          "a = 1 + 2")
  ("def f(a,b=1):"  "def f(a, b = 1):")
  ("a+=1"           "a += 1")
  ("a-=1"           "a -= 1")
  ("a*=2"           "a *= 2")
  ("a%b"            "a % b")
  ("\"%d\"%3"       "\"%d\" % 3")
  ("a**b"           "a**b")
  ("x[1:2]"         "x[1:2]")
  ("pd.read_csv()"  "pd.read_csv()"))

(es-deftest es-python-fixes python
  "Python cases fixed in version 6."
  ("a!=b"            "a != b")
  ("f(*args,**kw)"   "f(*args, **kw)")
  ("def f(a,*,b):"   "def f(a, *, b):")
  ("[*a,*b]"         "[*a, *b]")
  ("a*b"             "a * b")
  ("a/b"             "a / b")
  ("a//b"            "a // b")
  ("a//=2"           "a //= 2")
  ("def f(a,/):"     "def f(a, /):")
  ("lambda x:x+1"    "lambda x: x + 1")
  ("{'a':1}"         "{'a': 1}")
  ("{'a':-1}"        "{'a': -1}")
  ("x[1:-1]"         "x[1:-1]")
  ("if x:"           "if x:")
  ("(n:=10)"         "(n := 10)")
  ("f(-1)"           "f(-1)")
  ("x[-1]"           "x[-1]")
  ("(1,-2)"          "(1, -2)")
  ("return -1"       "return -1")
  ("a=-1"            "a = -1")
  ("a-b"             "a - b")
  ("1e-5"            "1e-5")
  ("def f()->int:"   "def f() -> int:"))

(ert-deftest es-python-ts-mode ()
  "Modes derived from `python-base-mode' get the Python rules."
  (skip-unless (fboundp 'python-base-mode))
  (with-temp-buffer
    (delay-mode-hooks (python-base-mode))
    (electric-spacing-mode 1)
    (should (eq electric-spacing-rules electric-spacing-python-rules))))

(provide 'electric-spacing-test)

;;; electric-spacing-test.el ends here
