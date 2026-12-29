(import (chezscheme) (test) (org-syntax))

(define (repeat n piece)
  (call-with-string-output-port
    (lambda (out) (do ([i 0 (+ i 1)]) ((= i n)) (put-string out piece)))))

(define (nested n left right)
  (string-append (repeat n left) "x" (repeat n right)))

(define (count-kind tree kind)
  (let ([count 0])
    (let visit ([node tree])
      (when (eq? (org-kind node) kind) (set! count (+ count 1)))
      (vector-for-each visit (org-children node)))
    count))

;; Allocation misses repeated searches that only read text. Engine ticks
;; count loop iterations and calls without depending on the machine's load.
(define (parse-work s types)
  (define fuel 10000000)
  (let loop ([engine (make-engine (lambda () (org-parse s '() types)))] [used 0])
    (engine fuel
      (lambda (left tree) (values tree (+ used (- fuel left))))
      (lambda (more) (loop more (+ used fuel))))))

(define (doubling name n text registrations check-tree)
  (define (sample n)
    (let* ([s (text n)] [types (registrations n)]
           [size (fold-left (lambda (sum type) (+ sum (string-length type))) (string-length s) types)])
      (let-values ([(tree ticks) (parse-work s types)])
        (check-equal? (string-length s) (org-end tree))
        (check-tree n s tree)
        (/ ticks size))))
  (test name
    ;; List indentation and sets of successively longer names can quadruple
    ;; in size when depth doubles, so compare work per input character.
    (let* ([small (sample n)] [large (sample (* n 2))])
      (check (< large (* 3/2 small))))))

(define (ordinary n) '())
(define (path-length tree i) (vector-length (org-path-at tree i)))

(doubling "citations inside bold" 1000
  (lambda (n) (nested n "[cite:@a *" "*]")) ordinary
  (lambda (n s tree)
    (check-equal? (+ (* 3 n) 3) (path-length tree (* n 10)))
    (check-equal? n (count-kind tree 'citation-reference))))

(doubling "nested inline footnote definitions" 1000
  (lambda (n) (nested n "[fn::" "]")) ordinary
  (lambda (n s tree)
    (check-equal? (+ n 3) (path-length tree (* n 5)))
    (check-equal? n (count-kind tree 'footnote-reference))))

(doubling "links in emphasized descriptions" 1000
  (lambda (n) (repeat n "[[u][*http://ex*]] ")) ordinary
  (lambda (n s tree)
    (check-equal? (* 2 n) (count-kind tree 'link))
    (check-equal? 6 (path-length tree 7))))

(doubling "unclosed description prefixes share the first closer" 1000
  (lambda (n) (nested n "[[u][*" "*]]")) ordinary
  (lambda (n s tree)
    (check-equal? 1 (count-kind tree 'link))
    (check-equal? 1 (count-kind tree 'bold))))

(doubling "alternating script delimiters have bounded depth" 1000
  (lambda (n) (nested n "a_{b^(" ")}")) ordinary
  (lambda (n s tree)
    (check-equal? 3 (count-kind tree 'subscript))
    (check-equal? 3 (count-kind tree 'superscript))))

(doubling "nested emphasis" 1000
  (lambda (n) (nested n "*" "*")) ordinary
  (lambda (n s tree) (check-equal? (+ n 3) (path-length tree n))))

(doubling "macros close at the first terminator" 1000
  (lambda (n) (nested n "{{{m(" ")}}}")) ordinary
  (lambda (n s tree)
    (check-equal? 1 (count-kind tree 'macro))
    (check-equal? (+ (* n 5) 5) (org-end (vector-ref (org-path-at tree 0) 0)))))

(doubling "nested inline call arguments" 1000
  (lambda (n) (nested n "call_f(" ")")) ordinary
  (lambda (n s tree)
    (check-equal? 1 (count-kind tree 'inline-babel-call))
    (check-equal? (string-length s) (org-end (vector-ref (org-path-at tree 0) 0)))))

(doubling "nested block call arguments" 1000
  (lambda (n) (string-append "#+call: f" (nested n "(" ")"))) ordinary
  (lambda (n s tree)
    (let ([args (org-part (vector-ref (org-path-at tree 0) 0) 'arguments)])
      (check-equal? (- (* 2 n) 1) (- (org-end args) (org-start args))))))

(doubling "nested list items" 300
  (lambda (n)
    (call-with-string-output-port
      (lambda (out)
        (do ([i 0 (+ i 1)]) ((= i n))
          (put-string out (make-string i #\space)) (put-string out "- x\n"))))) ordinary
  (lambda (n s tree)
    (check-equal? n (count-kind tree 'item))
    (check-equal? (+ (* 2 n) 3) (path-length tree (- (string-length s) 2)))))

(doubling "emphasis in caption options" 1000
  (lambda (n) (string-append "#+caption[" (nested n "*" "*") "]: text\n| a |")) ordinary
  (lambda (n s tree) (check-equal? (+ n 4) (path-length tree (+ 10 n)))))

(doubling "runs of captions with nested brackets" 1000
  (lambda (n) (string-append (repeat n "#+caption[short [v]]: *x*\n") "| a |")) ordinary
  (lambda (n s tree)
    (check-equal? n (count-kind tree 'bold))
    (check-equal? (+ n 1) (vector-length (org-children (vector-ref (org-path-at tree 0) 1))))))

(doubling "nested blocks" 500
  (lambda (n)
    (call-with-string-output-port
      (lambda (out)
        (do ([i 0 (+ i 1)]) ((= i n)) (fprintf out "#+begin_b~d\n" i))
        (put-string out "x\n")
        (do ([i (- n 1) (- i 1)]) ((< i 0)) (fprintf out "#+end_b~d\n" i))))) ordinary
  (lambda (n s tree) (check-equal? n (count-kind tree 'special-block))))

(doubling "radio target fallback after a long word" 1000
  (lambda (n)
    (let ([target (string-append (repeat n "a ") "a")])
      (string-append "<<<" target ">>>\n" (make-string n #\x) " " target))) ordinary
  (lambda (n s tree)
    (check-equal? 1 (count-kind tree 'radio-target))
    (check-equal? 1 (count-kind tree 'link))))

(doubling "many valid type starts at one colon with no usable path" 64
  (lambda (n) (string-append (repeat n "a-") "a:" (make-string (* n n) #\!)))
  (lambda (n) (map (lambda (i) (string-append (repeat i "a-") "a")) (iota (+ 1 n))))
  (lambda (n s tree)
    (check-equal? 0 (count-kind tree 'link))
    (check-equal? 'paragraph (org-kind (vector-ref (org-path-at tree 0) 0)))))

(doubling "many distinct registered suffixes" 1000
  (lambda (n) "一:abc")
  (lambda (n) (map (lambda (i) (string (integer->char (+ #x4e00 i)))) (iota n)))
  (lambda (n s tree) (check-equal? 1 (count-kind tree 'link))))

(doubling "successive footnote definitions" 500
  (lambda (n) (repeat n "[fn:a] text [fn::inner]\n")) ordinary
  (lambda (n s tree)
    (check-equal? n (count-kind tree 'footnote-definition))
    (check-equal? n (count-kind tree 'footnote-reference))))

(doubling "nested headings" 300
  (lambda (n)
    (call-with-string-output-port
      (lambda (out)
        (do ([i 1 (+ i 1)]) ((> i n))
          (put-string out (make-string i #\*)) (put-string out " x\n"))))) ordinary
  (lambda (n s tree)
    (check-equal? n (count-kind tree 'headline))
    (check-equal? (+ 1 n) (path-length tree (- (string-length s) 2)))))

(doubling "unmatched openers cannot swallow later headings" 1000
  (lambda (n) (string-append (repeat n "#+begin_src x\n:drawer:\n\\begin{a}\n") "* end\n")) ordinary
  (lambda (n s tree)
    (check-equal? 1 (count-kind tree 'headline))
    (check-equal? 1 (count-kind tree 'paragraph))
    (check-equal? n (count-kind tree 'latex-fragment))))

(doubling "unclosed macros and inline calls" 1000
  (lambda (n) (repeat n "{{{m( call_f( src_c{ *x* ")) ordinary
  (lambda (n s tree)
    (check-equal? 0 (count-kind tree 'macro))
    (check-equal? 0 (count-kind tree 'inline-babel-call))
    (check-equal? n (count-kind tree 'bold))))

(define (todo-words n)
  (apply string-append (map (lambda (i) (format "W~a " i)) (iota n))))

(define (check-last-word tree name type)
  (check-equal? name (vector-ref (org-property tree 'done-words) 0))
  (check-equal? type (org-property (vector-ref (org-children tree) (- (vector-length (org-children tree)) 1)) 'todo-type)))

(doubling "a long TODO sequence with a bar" 1000
  (lambda (n) (string-append "#+TODO: " (todo-words n) "| DEFER\n* W0 title\n")) ordinary
  (lambda (n s tree)
    (check-equal? (+ n 1) (vector-length (org-property tree 'todo-words)))
    (check-last-word tree "DEFER" 'todo)))

(doubling "a long TODO sequence without a bar" 1000
  (lambda (n) (string-append "#+SEQ_TODO: " (todo-words n) "\n* W" (number->string (- n 1)) " title\n")) ordinary
  (lambda (n s tree)
    (check-equal? n (vector-length (org-property tree 'todo-words)))
    (check-last-word tree (format "W~a" (- n 1)) 'done)))
