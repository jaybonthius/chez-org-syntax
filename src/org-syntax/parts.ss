(define (switches-end s start end)
  (let loop ([i start] [last start])
    (let* ([next (fx+ i 2)]
           [z (cond [(or (prefix? s i end "-n") (prefix? s i end "+n"))
                     (let ([p (blanks s next end)])
                       (if (and (fx< p end) (digit? (string-ref s p))) (digits s p end) next))]
                    [(or (prefix? s i end "-i") (prefix? s i end "-k") (prefix? s i end "-r")) next]
                    [(prefix? s i end "-l")
                     (let* ([p (blanks s next end)]
                            [q (and (at? s p end #\") (find-char s (fx+ p 1) end #\"))])
                       (and q (fx+ q 1)))]
                    [else #f])])
      (cond [(not z) last]
            [(and (fx< z end) (blank? (string-ref s z))) (loop (blanks s z end) z)]
            [else z]))))

(define (block-parts s l kind)
  (let* ([start (line-first l)] [end (trim s start (line-end l))]
         [a (fx+ start 8)] [b (word-end s a end)]
         [first (blanks s b end)]
         [label (case kind [(src-block) 'language] [(export-block) 'backend] [(dynamic-block) 'name] [else #f])]
         [last (if label (word-end s first end) first)]
         [i (blanks s last end)]
         [j (case kind [(src-block) (switches-end s i end)] [(example-block) end] [else i])])
    (list (between 'name a b) (and label (between label first last))
          (between 'switches i j) (between 'parameters (blanks s j end) end))))

(define (property-parts s l)
  (let* ([a (line-first l)] [b (line-end l)] [end (word-end s a b)] [z (fx- end 1)])
    (and (at? s a b #\:) (fx> z (fx+ a 1)) (at? s z b #\:)
         (let ([value (blanks s end b)])
           (list (make-range 'key (fx+ a 1) z) (make-range 'value value (trim s value b)))))))

(define (description-end s start end)
  (let loop ([i (fx- end 2)])
    (and (fx> i start)
         (if (and (prefix? s i end "::") (blank? (string-ref s (fx- i 1)))
                  (or (fx= (fx+ i 2) end) (blank? (string-ref s (fx+ i 2)))))
             i (loop (fx- i 1))))))

(define (item-counter s a b)
  (and (prefix? s a b "[@")
       (let* ([i (fx+ a (if (prefix? s a b "[@start:") 8 2))]
              [j (if (and (fx< i b) (letter? (string-ref s i))) (fx+ i 1) (digits s i b))])
         (and (fx> j i) (at? s j b #\]) (make-range 'counter a (fx+ j 1))))))

(define (counter-value s counter)
  (and counter
       (let* ([i (range-start counter)] [end (fx- (range-end counter) 1)]
              [start (fx+ i (if (prefix? s i end "[@start:") 8 2))] [c (string-ref s start)])
         (cond [(letter? c) (fx- (char->integer (char-upcase c)) 64)]
               ;; Converting arbitrarily long digit runs need not be linear.
               [else (let ([digits (substring s start end)]) (lambda () (string->number digits)))]))))

(define (item-box s i end)
  (and (at? s i end #\[) (at? s (fx+ i 2) end #\])
       (memv (string-ref s (fx+ i 1)) '(#\space #\x #\X #\-))
       (or (fx= (fx+ i 3) end) (blank? (string-ref s (fx+ i 3))))
       (make-range 'checkbox i (fx+ i 3))))
