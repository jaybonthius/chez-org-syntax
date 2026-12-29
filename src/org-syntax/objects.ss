(define (delimiter-index s start limit)
  (let ([index (make-fxvector (fx- limit start) -1)])
    (define (pair! stack i)
      (unless (null? stack) (fxvector-set! index (fx- (car stack) start) i))
      (if (null? stack) stack (cdr stack)))
    (let loop ([i start] [square '()] [round '()] [brace '()])
      (if (fx>= i limit) index
          (let ([j (fx+ i 1)])
            (case (string-ref s i)
              [(#\[) (loop j (cons i square) round brace)]
              [(#\]) (loop j (pair! square i) round brace)]
              [(#\() (loop j square (cons i round) brace)]
              [(#\)) (loop j square (pair! round i) brace)]
              [(#\{) (loop j square round (cons i brace))]
              [(#\}) (loop j square round (pair! brace i))]
              [else (loop j square round brace)]))))))

(define (objects s settings start limit context)
  (define pairs #f)
  (define cache '())
  (define radio (and (not (eq? context 'radio)) (settings-radio settings)))
  (define (balanced i end)
    (unless pairs (set! pairs (delimiter-index s start limit)))
    (let ([p (fxvector-ref pairs (fx- i start))]) (and (fx<= 0 p) (fx< p end) p)))
  ;; Opening positions advance even when a match recurses. A failed search
  ;; need never read the same suffix again for the same delimiter.
  (define (next key from pred)
    (let ([cell (assv key cache)])
      (if (and cell (fx>= (cdr cell) from)) (cdr cell)
          (let find ([i from])
            (if (or (fx>= i limit) (pred i))
                (begin
                  (if cell (set-cdr! cell i) (set! cache (cons (cons key i) cache)))
                  i)
                (find (fx+ i 1)))))))
  (define (search key from end pattern)
    (let ([j (next key from (lambda (j) (prefix? s j limit pattern)))])
      (and (fx<= (fx+ j (string-length pattern)) end) j)))
  (define (emphasis i a end c)
    (define (close? j)
      (and (char=? c (string-ref s j)) (not (border-space? (string-ref s (fx- j 1))))))
    (and (fx< (fx+ i 2) end)
         (or (fx= i a) (before-emphasis? (string-ref s (fx- i 1))))
         (not (border-space? (string-ref s (fx+ i 1))))
         (let* ([j (next c (fx+ i 2)
                     (lambda (j) (and (close? j) (or (fx= (fx+ j 1) limit)
                                                      (after-emphasis? (string-ref s (fx+ j 1)))))))]
                [z (if (fx< j end) j (and (close? (fx- end 1)) (fx- end 1)))]
                [kind (emphasis-kind c)])
           (and z (node kind i (fx+ z 1)
                    (if (memq kind '(code verbatim)) '() (scan (fx+ i 1) z 'inline))
                    (list (make-range 'open i (fx+ i 1)) (make-range 'close z (fx+ z 1)))
                    (list (make-range 'value (fx+ i 1) z)))))))
  (define (script-close i end)
    (let ([z (balanced i end)] [open (string-ref s i)])
      (and z (let loop ([k (fx+ i 1)] [depth 1])
               (cond [(fx= k z) z]
                     [(char=? (string-ref s k) open)
                      (and (fx< depth 3) (loop (fx+ k 1) (fx+ depth 1)))]
                     [(char=? (string-ref s k) (string-ref s z)) (loop (fx+ k 1) (fx- depth 1))]
                     [else (loop (fx+ k 1) depth)])))))
  (define (script i a end c)
    (let ([j (fx+ i 1)])
      (and (fx> i a) (fx< j end) (not (border-space? (string-ref s (fx- i 1))))
           (let* ([enclosed? (memv (string-ref s j) '(#\{ #\())]
                  [z (if enclosed? (script-close j end) (script-end s j end))]
                  [left (if enclosed? (fx+ j 1) j)])
             (and z
                  (node (if (char=? c #\_) 'subscript 'superscript) i (if enclosed? (fx+ z 1) z)
                    (scan left z 'inline)
                    (list (make-range 'open i left) (and enclosed? (make-range 'close z (fx+ z 1))))
                    (list (make-range 'value left z))))))))
  (define (bracket-link i end)
    (let* ([a (fx+ i 2)] [b (and (at? s (fx+ i 1) end #\[) (bracket-target-end s a end))])
      (and b
           (cond
             [(at? s (fx+ b 1) end #\]) (link-node s settings 'bracket i (fx+ b 2) a b #f '())]
             [(at? s (fx+ b 1) end #\[)
              (let* ([start (fx+ b 2)] [z (search 'description (fx+ start 1) end "]]")])
                (and z (link-node s settings 'bracket i (fx+ z 2) a b (make-range 'description start z)
                         (scan start z 'description))))]
             [else #f]))))
  (define (angle-link i end)
    (let* ([a (fx+ i 1)] [colon (link-colon s a end settings)]
           [close (and colon (search 'angle (fx+ colon 1) end ">"))])
      (and close (link-node s settings 'angle i (fx+ close 1) a close #f '()))))
  (define last-colon -1)
  (define starts '())
  (define (plain-link i end)
    (let ([colon (next 'type i (lambda (j) (not (scheme-char? (string-ref s j)))))])
      (and (at? s colon end #\:)
           (begin
             (unless (fx= colon last-colon)
               (set! last-colon colon)
               (set! starts (matching-starts s i colon (settings-suffixes settings))))
             (let drop ()
               (when (and (pair? starts) (fx< (car starts) i))
                 (set! starts (cdr starts)) (drop)))
             (and (pair? starts) (fx= (car starts) i)))
           (let* ([start (fx+ colon 1)] [z (plain-end s start end)])
             ;; All remaining spellings at this colon have the same path.
             (cond [(fx> z (fx+ start 1)) (link-node s settings 'plain i z i z #f '())]
                   [else (set! starts '()) #f])))))
  (define (target i end)
    (and (at? s (fx+ i 1) end #\<)
         (let* ([radio? (at? s (fx+ i 2) end #\<)] [n (if radio? 3 2)]
                [a (fx+ i n)] [b (skip s a end (lambda (c) (not (memv c '(#\< #\> #\return #\newline)))))])
           (and (fx> b a) (not (blank? (string-ref s a))) (not (blank? (string-ref s (fx- b 1))))
                (prefix? s b end (if radio? ">>>" ">>"))
                (node (if radio? 'radio-target 'target) i (fx+ b n) (if radio? (scan a b 'target) '())
                  (list (make-range 'open i a) (make-range 'close b (fx+ b n))) (list (make-range 'value a b)))))))
  (define (footnote i end)
    (and (prefix? s i end "[fn:")
         (let* ([a (fx+ i 4)] [b (skip s a end footnote-label?)] [label (between 'label a b)]
                [body (at? s b end #\:)] [z (and body (balanced i end))])
           (cond
             [z (node 'footnote-reference i (fx+ z 1) (scan (fx+ b 1) z 'footnote)
                  (list (make-range 'open i (fx+ b 1)) (make-range 'close z (fx+ z 1)))
                  (list label (make-range 'body (fx+ b 1) z)) '((type . inline)))]
             [(and label (at? s b end #\]))
              (node 'footnote-reference i (fx+ b 1) '()
                (list (make-range 'open i a) (make-range 'close b (fx+ b 1))) (list label) '((type . standard)))]
             [else #f]))))
  (define (citation-key? c)
    (or (alphanumeric? c)
        (and (char<=? #\! c #\~) (not (memv c '(#\" #\, #\; #\= #\[ #\\ #\]))))))
  (define (key-start? i)
    (and (at? s i limit #\@) (fx< (fx+ i 1) limit) (citation-key? (string-ref s (fx+ i 1)))))
  (define (reference a at b end)
    (let* ([start (fx+ at 1)] [z (skip s start b citation-key?)]
           [prefix (scan a at 'citation)] [suffix (scan z b 'citation)])
      (node 'citation-reference a end (append prefix suffix)
        (list (make-range 'prefix at start) (between 'separator b end))
        (list (make-range 'key start z) (between 'prefix a at) (between 'suffix z b)))))
  (define (citation-body i style open close)
    (define a (skip s open close space?))
    (define z (let trim ([j close])
                (if (and (fx> j a) (space? (string-ref s (fx- j 1)))) (trim (fx- j 1)) j)))
    ;; A semicolon need not introduce a reference. In @a;see;@b the
    ;; intervening "see;" belongs to the second reference.
    (let loop ([j a] [previous #f] [prefix #f] [children '()])
      (let* ([at (next 'citation-key j key-start?)]
             [b (fxmin z (next 'semicolon j (lambda (k) (char=? (string-ref s k) #\;))))]
             [end (if (fx= b z) z (fx+ b 1))])
        (cond
          [(fx< at b)
           (let* ([prefix (or prefix (and (not previous) (fx> j a) (fx- j 1)))]
                  [children (if (and prefix (not previous)) (reverse (scan a prefix 'citation)) children)]
                  [ref (reference (or previous j) at b end)])
             (loop end end prefix (cons ref children)))]
          [(fx< b z) (loop end previous prefix children)]
          [previous
           (node 'citation i (fx+ close 1) (append (reverse children) (scan j z 'citation))
             (list (make-range 'open i open) (and prefix (make-range 'separator prefix (fx+ prefix 1)))
                   (make-range 'close close (fx+ close 1)))
             (list style (and prefix (between 'prefix a prefix)) (between 'suffix j z)))]
          [else #f]))))
  (define (citation i end)
    (and (prefix? s i end "[cite")
         (let* ([a (fx+ i 5)] [b (if (at? s a end #\/) (skip s a end (lambda (c) (or (label? c) (char=? c #\/)))) a)]
                [z (and (at? s b end #\:) (balanced i end))])
           (and z (fx< (next 'citation-key (fx+ b 1) key-start?) z)
                (citation-body i (between 'style (fx+ a 1) b) (fx+ b 1) z)))))
  (define (read-at i a end c mode)
    (define minimal? (eq? mode 'target))
    (define link? (not (memq mode '(target citation description))))
    (define dates? (not (memq mode '(target description))))
    (or (and radio link?
             (let ([j (hashtable-ref radio i #f)])
               (and j (fx<= j end)
                    (or (fx= i a) (not (radio-word? (string-ref s (fx- i 1)))))
                    (or (fx= j end) (not (radio-word? (string-ref s j))))
                    (link-node s settings 'radio i j i j #f (objects s settings i j 'radio)))))
        (case c
          [(#\* #\/ #\+ #\= #\~) (emphasis i a end c)]
          [(#\_) (or (emphasis i a end c) (script i a end c))]
          [(#\^) (script i a end c)]
          [(#\$) (dollar-math s i a end search)]
          [(#\\) (backslash-object s i a end search (not (memq mode '(title tag cell citation target description))))]
          [(#\[) (and (not minimal?)
                     (or (and link? (bracket-link i end))
                         (and dates? (timestamp s i end))
                         (and link? (not (eq? mode 'caption)) (footnote i end))
                         (and link? (citation i end))
                         (and (not (eq? mode 'cell)) (cookie s i end))))]
          [(#\<) (and dates? (or (target i end) (timestamp s i end) (and link? (angle-link i end))))]
          [(#\{) (and (not minimal?) (macro-at s i end search))]
          [(#\@) (and (not minimal?) (snippet s i end search))]
          [else
           (and (not minimal?) (alphanumeric? c) (or (fx= i a) (not (alphanumeric? (string-ref s (fx- i 1)))))
                (or (and (not (eq? mode 'cell)) (or (prefix? s i end "src_") (prefix? s i end "call_"))
                         (inline-source s i end balanced next))
                    (and link? (plain-link i end))))])))
  (define (scan a end mode)
    (let loop ([i a] [acc '()])
      (cond [(fx>= i end) (reverse acc)]
            [(read-at i a end (string-ref s i) mode)
             => (lambda (obj) (loop (range-end obj) (cons obj acc)))]
            [(or (letter? (string-ref s i)) (digit? (string-ref s i)))
             (let word ([j (fx+ i 1)])
               (if (and (fx< j end) (or (letter? (string-ref s j)) (digit? (string-ref s j))))
                   (word (fx+ j 1)) (loop j acc)))]
            [else (loop (fx+ i 1) acc)])))
  (scan start limit (if (eq? context 'radio) 'target context)))
