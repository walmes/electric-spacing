;;; electric-spacing-bench.el --- Keystroke latency benchmark  -*- lexical-binding: t; -*-

;;; Commentary:

;; Measures the time per keystroke at the end of a large R buffer.  Run
;; with `make bench'.  The cost must not grow with the buffer size.

;;; Code:

(require 'electric-spacing-r)
(require 'ess-r-mode)

(dolist (lines '(200 20000))
  (with-temp-buffer
    (ess-r-mode)
    (electric-spacing-mode 1)
    (dotimes (_ lines)
      (insert "x <- mean(c(1, 2, 3), na.rm = TRUE)\n"))
    (goto-char (point-max))
    (let ((keys (string-to-list "a(-x).y~z+1"))
          (n 50)
          (t0 (float-time)))
      (dotimes (_ n)
        (dolist (c keys)
          (let ((last-command-event c))
            (self-insert-command 1))))
      (princ (format "%6d lines: %.3f ms/keystroke\n" lines
                     (/ (* 1000 (- (float-time) t0))
                        (* n (length keys))))))))

;;; electric-spacing-bench.el ends here
