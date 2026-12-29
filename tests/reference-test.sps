(import (chezscheme) (test) (org-syntax))
(include "rows.ss")

(call-with-input-file "tests/answers.ss"
  (lambda (p)
    (let loop ([count 0])
      (let ([entry (read p)])
        (if (eof-object? entry)
            (printf "~a reference documents\n" count)
            (let ([name (car entry)] [s (cadr entry)] [expected (caddr entry)])
              (test name (check-equal? (rows s (org-parse s)) expected))
              (loop (+ 1 count))))))))
