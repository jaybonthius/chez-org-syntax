(import (chezscheme) (test) (org-syntax))
(include "rows.ss")
(include "ranges.ss")

(call-with-input-file "tests/answers.ss"
  (lambda (p)
    (let loop ([count 0])
      (let ([entry (read p)])
        (if (eof-object? entry)
            (printf "~a reference documents\n" count)
            (let ([name (car entry)] [s (cadr entry)] [expected (caddr entry)])
              (test name
                (let ([tree (org-parse s)])
                  (check-ranges s tree)
                  (check-equal? expected (rows s tree))))
              (loop (+ 1 count))))))))
