(define (emphasis-kind c)
  (case c
    [(#\*) 'bold] [(#\/) 'italic] [(#\_) 'underline] [(#\+) 'strike-through]
    [(#\=) 'verbatim] [(#\~) 'code] [else #f]))

(define (border-space? c) (or (char-whitespace? c) (char=? c #\x200b)))

(define (before-emphasis? c)
  (or (border-space? c) (memv c '(#\- #\( #\' #\" #\{))))

(define (after-emphasis? c)
  (or (border-space? c) (memv c '(#\- #\. #\, #\; #\: #\! #\? #\' #\" #\) #\} #\\ #\[))))

(define (script-end s i end)
  (and (fx< i end)
       (if (at? s i end #\*) (fx+ i 1)
           (let loop ([j (if (memv (string-ref s i) '(#\+ #\-)) (fx+ i 1) i)] [last #f])
             (cond [(fx= j end) last]
                   [(alphanumeric? (string-ref s j)) (loop (fx+ j 1) (fx+ j 1))]
                   [(memv (string-ref s j) '(#\. #\, #\\)) (loop (fx+ j 1) last)]
                   [else last])))))

(define (literal kind start end a b parts)
  (node kind start end '()
    (list (between 'open start a) (between 'close b end))
    (cons (make-range 'value a b) parts)))

(define (dollar-math s i a end search)
  (let ([j (fx+ i 1)])
    (and (fx< j end)
         (cond
           [(at? s j end #\$)
            (let ([z (search 'display (fx+ j 1) end "$$")])
              (and z (literal 'latex-fragment i (fx+ z 2) (fx+ j 1) z '())))]
           [(and (or (fx= i a) (not (at? s (fx- i 1) end #\$)))
                 (not (char-whitespace? (string-ref s j))) (not (memv (string-ref s j) '(#\, #\. #\;))))
            (let ([z (find-char s (fx+ j 1) end #\$)])
              (and z (not (char-whitespace? (string-ref s (fx- z 1))))
                   (not (memv (string-ref s (fx- z 1)) '(#\, #\.)))
                   (or (fx= (fx+ z 1) end)
                       (let ([c (string-ref s (fx+ z 1))])
                         (or (char-whitespace? c) (and (not (char=? c #\-)) (memq (char-general-category c) '(Pi Pf Pd)))
                             (memv c '(#\. #\, #\; #\: #\! #\? #\' #\" #\( #\) #\[ #\] #\{ #\} #\< #\> #\@ #\# #\x3002)))))
                   (literal 'latex-fragment i (fx+ z 1) j z '())))]
           [else #f]))))

(define (fragment-close s p end)
  (let* ([open (string-ref s p)] [close (if (char=? open #\[) #\] #\})])
    (let loop ([i (fx+ p 1)])
      (and (fx< i end)
           (let ([c (string-ref s i)])
             (cond [(char=? c close) i]
                   [(or (char=? c open) (memv c '(#\{ #\} #\return #\newline))) #f]
                   [else (loop (fx+ i 1))]))))))

(define (backslash-object s i a end search breaks?)
  (let ([j (fx+ i 1)])
    (and (fx< j end)
         (case (string-ref s j)
           [(#\\)
            (and breaks? (or (fx= i a) (not (at? s (fx- i 1) end #\\)))
                 (let ([z (blanks s (fx+ j 1) end)])
                   (and (or (fx= z end) (at? s z end #\newline) (prefix? s z end "\r\n"))
                        (node 'line-break i (fx+ j 1) '() (list (make-range 'break i (fx+ j 1))) '()))))]
           [(#\( #\[)
            (let* ([paren? (char=? (string-ref s j) #\()]
                   [z (search (if paren? 'paren 'bracket) (fx+ j 1) end (if paren? "\\)" "\\]"))])
              (and z (literal 'latex-fragment i (fx+ z 2) (fx+ j 1) z '())))]
           [(#\_) (and (at? s (fx+ j 1) end #\space)
                       (let ([k (skip s (fx+ j 1) end (lambda (c) (char=? c #\space)))])
                         (and (fx<= (fx- k j) 21) (literal 'entity i k j k (list (make-range 'name j k))))))]
           [else
            (let ([k (skip s j end letter?)])
              (and (fx> k j)
                   (let* ([z (entity-end s j k end)] [name (make-range 'name j (or z k))])
                     (if z
                         (literal 'entity i (if (prefix? s z end "{}") (fx+ z 2) z) j z (list name))
                         (let args ([p (if (at? s k end #\*) (fx+ k 1) k)] [parts '()])
                           (cond
                             [(and (fx< p end) (memv (string-ref s p) '(#\[ #\{)) (fragment-close s p end))
                              => (lambda (z) (args (fx+ z 1) (cons (make-range 'argument (fx+ p 1) z) parts)))]
                             [else (literal 'latex-fragment i p j p (cons name (reverse parts)))]))))))]))))

(define (call-parts s a b)
  (let* ([end (skip s a b (lambda (c) (and (not (space? c)) (not (memv c '(#\[ #\] #\( #\)))))))]
         [header (matching-close s end b #\[ #\])]
         [open (if header (fx+ header 1) end)]
         [close (matching-close s open b #\( #\))])
    (list (between 'name a end) (and header (make-range 'inside-header (fx+ end 1) header))
          (and close (make-range 'arguments (fx+ open 1) close))
          (between 'end-header (blanks s (if close (fx+ close 1) open) b) b))))

(define (inline-source s i end balanced next)
  (let* ([source? (prefix? s i end "src_")]
         [a (fx+ i (if source? 4 5))]
         [b (next 'source a (lambda (j)
                              (let ([c (string-ref s j)])
                                (or (space? c) (memv c '(#\[ #\] #\( #\) #\{ #\}))))))]
         [head (and (at? s b end #\[) (balanced b end))]
         [open (if head (fx+ head 1) b)]
         [close (and (fx> b a) (at? s open end (if source? #\{ #\()) (balanced open end))])
    (and close
         (let* ([j (fx+ close 1)] [tail (and (not source?) (at? s j end #\[) (balanced j end))]
                [z (if tail (fx+ tail 1) j)])
           (literal (if source? 'inline-src-block 'inline-babel-call) i z (fx+ open 1) close
             (list (make-range (if source? 'language 'name) a b)
                   (and head (make-range (if source? 'parameters 'inside-header) (fx+ b 1) head))
                   (make-range (if source? 'body 'arguments) (fx+ open 1) close)
                   (and tail (make-range 'end-header (fx+ j 1) tail))))))))

(define (macro-at s i end search)
  (let ([a (fx+ i 3)])
    (and (prefix? s i end "{{{") (fx< a end) (letter? (string-ref s a))
         (let* ([b (skip s a end label?)] [args (and (at? s b end #\() (search 'macro (fx+ b 1) end ")}}}"))]
                [z (if args (fx+ args 1) b)])
           (and (prefix? s z end "}}}")
                (literal 'macro i (fx+ z 3) a z
                  (list (make-range 'name a b) (and args (make-range 'arguments (fx+ b 1) args)))))))))

(define (snippet s i end search)
  (and (prefix? s i end "@@")
       (let* ([a (fx+ i 2)] [b (skip s a end label?)]
              [z (and (fx> b a) (at? s b end #\:) (search 'snippet (fx+ b 1) end "@@"))])
         (and z (literal 'export-snippet i (fx+ z 2) (fx+ b 1) z (list (make-range 'backend a b)))))))

(define (cookie s i end)
  (let* ([a (fx+ i 1)] [j (digits s a end)]
         [z (cond [(at? s j end #\%) (fx+ j 1)] [(at? s j end #\/) (digits s (fx+ j 1) end)] [else #f])])
    (and z (at? s z end #\])
         (literal 'statistics-cookie i (fx+ z 1) a z
           (list (make-range 'count a j) (if (at? s j end #\%) (make-range 'percent j z)
                                              (make-range 'total (fx+ j 1) z)))))))
