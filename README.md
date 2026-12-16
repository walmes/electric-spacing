Electric Spacing for R and Python
=================================

An Emacs minor mode that puts spaces around operators while you type.
It is tuned for R (in [ESS](https://ess.r-project.org/)) and also
supports Python.

Typing

```r
x<-c(a=1,b=-2)
fit<-lm(y~x+I(x^2),data=df)
if(n%%2==0){print(x[-1]/2)}else{x%>%summary()}
```

gives

```r
x <- c(a = 1, b = -2)
fit <- lm(y ~ x + I(x^2), data = df)
if (n %% 2 == 0) {print(x[-1] / 2)} else {x %>% summary()}
```

The rules know the context: a unary minus stays attached (`x[-1]`,
`c(1, -2)`, `1e-5`), `^` and `:` stay tight (`x^2`, `1:10`), and
nothing happens inside strings and comments.

This package started as a fork of William Xu's
[electric-spacing](https://github.com/xwl/electric-spacing) (formerly
*smart-operator*), adapted to R and Python.


Installation
------------

The package is made of three files, and all of them must be installed:

| File                         | Content                                  |
|------------------------------|------------------------------------------|
| `electric-spacing.el`        | the minor mode (the engine)              |
| `electric-spacing-r.el`      | the rules for R                          |
| `electric-spacing-python.el` | the rules for Python                     |

The language file is loaded automatically when the mode is turned on in
a buffer of that language.

> This package uses the same file name, `electric-spacing.el`, as the
> original package on MELPA. Do not install both.

### Doom Emacs

In `packages.el`:

```elisp
(package! electric-spacing-r
  :recipe (:host github
           :repo "walmes/electric-spacing"
           :files ("*.el")))
```

In `config.el`:

```elisp
(use-package! electric-spacing-r
  :config
  (add-hook 'ess-mode-hook #'electric-spacing-mode)
  (add-hook 'python-base-mode-hook #'electric-spacing-mode))
```

Then run `doom sync`.

To try a local clone (for example a development branch), point the
recipe to it:

```elisp
(package! electric-spacing-r
  :recipe (:local-repo "~/Projects/electric-spacing" :files ("*.el")))
```

### straight.el / use-package

```elisp
(use-package electric-spacing-r
  :straight (:host github :repo "walmes/electric-spacing" :files ("*.el"))
  :hook ((ess-mode . electric-spacing-mode)
         (python-base-mode . electric-spacing-mode)))
```

### Manual

Clone the repository, then:

```elisp
(add-to-list 'load-path "~/path/to/electric-spacing")
(require 'electric-spacing-r)
(add-hook 'ess-mode-hook #'electric-spacing-mode)
(add-hook 'python-base-mode-hook #'electric-spacing-mode)
```

`python-base-mode-hook` covers both `python-mode` and `python-ts-mode`
in Emacs 29 or later. In older versions, use `python-mode-hook`.

`electric-spacing-mode` is a buffer-local minor mode. It can also be
toggled by hand with `M-x electric-spacing-mode`. Its mode-line lighter
is `_+_`. Emacs 27.1 or later is required.


R
-

The style follows the
[tidyverse style guide](https://style.tidyverse.org/syntax.html#spacing).

| You type             | You get               | Notes                          |
|----------------------|-----------------------|--------------------------------|
| `a=b+c*d-e/f`        | `a = b + c * d - e / f` |                              |
| `a^2`, `1:10`        | `a^2`, `1:10`         | no spaces around `^` and `:`   |
| `a==b`, `a!=b`       | `a == b`, `a != b`    | also `<=`, `>=`, `&&`, `\|\|`  |
| `x<-5`, `x<<-5`      | `x <- 5`, `x <<- 5`   |                                |
| `5->x`, `5->>x`      | `5 -> x`, `5 ->> x`   |                                |
| `x< -5`              | `x < -5`              | a space after `<` makes it a comparison |
| `x[-1]`, `f(-x)`     | `x[-1]`, `f(-x)`      | unary minus                    |
| `a=-1`, `x*-1`       | `a = -1`, `x * -1`    | unary minus after an operator  |
| `1e-5`, `10^-5`      | `1e-5`, `10^-5`       |                                |
| `!x`, `f(!!x)`       | `!x`, `f(!!x)`        | negation, rlang's `!!`/`!!!`   |
| `a%in%b`             | `a %in% b`            | any `%op%`: `%%`, `%*%`, `%>%`, `%\|\|%`, ... |
| `x\|>f()`            | `x \|> f()`           | native pipe                    |
| `dt[,x:=1]`          | `dt[, x := 1]`        | data.table / rlang             |
| `y~x+z`, `y~.`       | `y ~ x + z`, `y ~ .`  | formulas                       |
| `if(x){`             | `if (x) {`            | also `for (`, `while (`, `function(x) {`, `repeat {` |
| `}else{`             | `} else {`            | also `} else if (`             |
| `x$a`, `pkg::f`, `x@a` | unchanged           |                                |

The comma is spaced by ESS itself, through `ess-smart-comma`, when
`ess-smart-operators` is non-nil:

```elisp
(add-hook 'ess-mode-hook (lambda () (setq ess-smart-operators t)))
```

### Shortcuts

Some operators that are long to type have a doubled-key shortcut:

| You type | You get                                           |
|----------|---------------------------------------------------|
| `a**b`   | `a %*% b`                                         |
| `a//b`   | `a %/% b`                                         |
| `x<<5`   | `x <<- 5`                                         |
| `x>>`    | `x %>%` followed by a new, indented line          |

Each can be turned off, and the pipe changed; see the options below.

### Assignment with ESS

The usual way to insert `<-` in ESS is its own command
(`ess-insert-assign`, often bound to `M--`). Both ways work: what that
command inserts is respected, and typing `<` then `-` also gives `<-`.


Python
------

| You type             | You get              | Notes                          |
|----------------------|----------------------|--------------------------------|
| `a=1+2*3`            | `a = 1 + 2 * 3`      |                                |
| `a+=1`, `a//=2`      | `a += 1`, `a //= 2`  | augmented assignments          |
| `a==b`, `a!=b`       | `a == b`, `a != b`   |                                |
| `a/b`, `a//b`        | `a / b`, `a // b`    |                                |
| `a**b`               | `a**b`               |                                |
| `f(*args,**kw)`      | `f(*args, **kw)`     | unpacking; also `def f(a, /, b, *, c)` |
| `(1,-2)`, `x[1:-1]`  | `(1, -2)`, `x[1:-1]` | unary minus, slices            |
| `{'a':1}`            | `{'a': 1}`           | dicts                          |
| `lambda x:x+1`       | `lambda x: x + 1`    |                                |
| `(n:=10)`            | `(n := 10)`          | walrus                         |
| `def f()->int:`      | `def f() -> int:`    |                                |


Typing spaces by hand
---------------------

You do not have to stop typing spaces around operators: a space typed
right after an operator that already got one is ignored, so `a = b`
typed in full gives `a = b`, not `a =  b`. Only that first space is
ignored, so extra spaces can still be added on purpose to align code.
Inside strings and comments, everything you type is kept as is.


Options
-------

All options are in the `electric-spacing` customization group
(`M-x customize-group RET electric-spacing`).

| Option                            | Default | Meaning |
|-----------------------------------|---------|---------|
| `electric-spacing-docs`           | `t`     | Leave strings and comments alone. |
| `electric-spacing-absorb-space`   | `t`     | Ignore a space typed right after a spaced operator. |
| `electric-spacing-languages`      | R, Python | Which major modes use which rules. |
| `electric-spacing-r-shortcuts`    | all     | Shortcuts on: `matrix-product` (`**`), `integer-division` (`//`), `pipe` (`>>`), `superassign` (`<<`). |
| `electric-spacing-r-pipe`         | `"%>%"` | Pipe given by `>>`, e.g. `"\|>"`. |
| `electric-spacing-r-pipe-newline` | `t`     | Break the line after the `>>` pipe. |

For example, to make `>>` give the native pipe on the same line:

```elisp
(setq electric-spacing-r-pipe "|>"
      electric-spacing-r-pipe-newline nil)
```


Development
-----------

The tests simulate typing in R and Python buffers:

```sh
make test       # run the ERT test suite
make compile    # byte-compile, warnings are errors
make bench      # time per keystroke in a large R buffer
```

The R tests need ESS. The Makefile looks for it in a Doom/straight or
package.el directory. Otherwise, pass it explicitly:
`make test ESS_DIR=/path/to/ess/lisp`.

To support another language, write a file with a rules alist (see
`electric-spacing-r-rules`) and add an entry to
`electric-spacing-languages`.


License
-------

GPL-3 or later. Originally written by William Xu; adapted to R and
Python by Walmes Zeviani.
