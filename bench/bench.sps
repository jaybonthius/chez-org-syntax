(import (chezscheme) (org-syntax))

(define (repeat n piece)
  (call-with-string-output-port
    (lambda (p) (do ([i 0 (fx+ i 1)]) ((fx= i n)) (put-string p piece)))))

(define (nested-list depth)
  (let* ([size (+ (* depth 4) (div (* depth (- depth 1)) 2))] [s (make-string size #\space)])
    (let loop ([k 0] [pos 0])
      (unless (= k depth)
        (string-copy! "- a\n" 0 s (+ pos k) 4)
        (loop (+ k 1) (+ pos k 4))))
    s))

(define (measure-with name text repeats parse)
  (define (milliseconds t) (+ (* 1000 (time-second t)) (/ (time-nanosecond t) 1e6)))
  (collect (collect-maximum-generation))
  (let ([start (statistics)])
    (do ([i 0 (+ i 1)]) ((= i repeats))
      (assert (= (string-length text) (org-end (parse text)))))
    (let ([used (sstats-difference (statistics) start)])
      (printf "~a (~a characters): ~,3f ms CPU, ~d bytes allocated per parse (~d parses)\n"
        name (string-length text) (/ (milliseconds (sstats-cpu used)) repeats)
        (quotient (sstats-bytes used) repeats) repeats)
      (flush-output-port))))

(define (measure name text repeats) (measure-with name text repeats org-parse))

(for-each
  (lambda (file)
    (let ([s (call-with-input-file file get-string-all)])
      (measure file (if (eof-object? s) "" s) 10)))
  (command-line-arguments))

(for-each (lambda (run) (measure run (repeat 100000 run) 1)) '("*" "[[" "{{{"))
(measure "nested emphasis" (string-append (make-string 10000 #\*) "x" (make-string 10000 #\*)) 1)
(let ([s (nested-list 10000)])
  (measure "nested list" s 1)
  (let ([path (org-path-at (org-parse s) (- (string-length s) 2))])
    (assert (= 10000 (length (filter (lambda (x) (eq? (org-kind x) 'item)) (vector->list path)))))))
(measure "open blocks" (repeat 100000 "#+begin_src x\n") 1)
(measure "open drawers" (repeat 100000 ":open:\n") 1)
(measure "open environments" (repeat 100000 "\\begin{eq}\n") 1)

(for-each
  (lambda (n)
    (let ([types (list (make-string (* 2 n) #\x))])
      (measure-with "link type" (string-append (repeat n "a-") ":abc") 1
        (lambda (s) (org-parse s '() types)))))
  '(1000 2000 4000 8000))

(for-each
  (lambda (n)
    (let ([s (string-append (repeat n "[cite:@a *") "x" (repeat n "*]"))])
      (measure "nested citations" s 1)
      (assert (= (+ (* 3 n) 3) (vector-length (org-path-at (org-parse s) (* 10 n)))))))
  '(1000 2000 4000 8000))
