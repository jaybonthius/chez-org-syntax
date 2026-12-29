(import (chezscheme) (org-syntax))
(include "rows.ss")
(include "ranges.ss")

(define (json x)
  (cond
    [(not x) (display "null")]
    [(list? x)
     (display "[")
     (unless (null? x)
       (json (car x))
       (for-each (lambda (y) (display ",") (json y)) (cdr x)))
     (display "]")]
    [(string? x)
     (display "\"")
     (string-for-each
       (lambda (c)
         (cond
           [(char<? c #\space) (printf "\\u~4,'0x" (char->integer c))]
           [(memv c '(#\" #\\)) (display #\\) (display c)]
           [else (display c)])) x)
     (display "\"")]
    [else (write x)]))

(call-with-input-file (car (command-line-arguments))
  (lambda (p)
    (let loop ()
      (let ([entry (read p)])
        (unless (eof-object? entry)
          (let* ([s (cadr entry)] [tree (org-parse s '("TODO" "DONE") (caddr entry))])
            (check-ranges s tree)
            (json (rows s tree)) (newline))
          (loop))))))
