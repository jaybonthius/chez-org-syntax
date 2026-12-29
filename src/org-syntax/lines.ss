(define-record-type line
  (sealed #t)
  (fields start end first indent kind data (mutable close)))

(define-record-type keyword
  (sealed #t)
  (fields name key-end option value affiliated?))

(define (keyword-at s a b)
  (let* ([key (fx+ a 2)]
         [k (skip s key b (lambda (c) (not (memv c '(#\space #\tab #\: #\[)))))]
         [name (string-upcase (substring s key k))]
         [dual? (member name '("CAPTION" "RESULTS"))]
         [close (and dual? (at? s k b #\[)
                     (let back ([p (fx- b 2)])
                       (and (fx> p k) (if (prefix? s p b "]:") p (back (fx- p 1))))))]
         [ordinary? (and (not close) (at? s k b #\[))]
         [k (if ordinary? (skip s k b (lambda (c) (not (memv c '(#\space #\tab #\:))))) k)]
         [name (if ordinary? (string-upcase (substring s key k)) name)]
         [j (if close (fx+ close 1) k)])
    (and (fx> k key) (at? s j b #\:)
         (make-keyword name k (and close (make-range 'option (fx+ k 1) close))
           (blanks s (fx+ j 1) b)
           (or (and dual? (not ordinary?)) (member name '("DATA" "HEADER" "HEADERS" "LABEL" "NAME" "PLOT"
                                    "RESNAME" "RESULT" "SOURCE" "SRCNAME" "TBLNAME"))
               (prefix? name 0 (string-length name) "ATTR_"))))))

(define (bullet-end s a b ind)
  (let* ([c (string-ref s a)]
         [j (cond [(or (memv c '(#\- #\+)) (and (fx> ind 0) (char=? c #\*))) (fx+ a 1)]
                  [(digit? c)
                   (let ([k (digits s a b)])
                     (and (fx< k b) (memv (string-ref s k) '(#\. #\))) (fx+ k 1)))]
                  [else #f])])
    (and j (or (fx= j b) (blank? (string-ref s j))) j)))

(define (environment-name s a b)
  (let ([end (skip s a b (lambda (c) (or (alphanumeric? c) (char=? c #\*))))])
    (and (fx> end a) (at? s end b #\}) (substring s a end))))

(define (classify s start a b indent)
  (define (line kind data) (make-line start b a indent kind data #f))
  (define (prefix str) (prefix? s a b str))
  (define (single?) (or (fx= (fx+ a 1) b) (at? s (fx+ a 1) b #\space)))
  (define (plan?) (or (prefix "SCHEDULED:") (prefix "DEADLINE:") (prefix "CLOSED:")))
  (define (text) (line 'text #f))
  (cond
    [(fx= a b) (line 'blank #f)]
    [(and (fx= indent 0) (at? s a b #\*)
          (let ([k (skip s a b (lambda (c) (char=? c #\*)))])
            (and (at? s k b #\space) (fx- k a)))) => (lambda (level) (line 'headline level))]
    [(bullet-end s a b indent) => (lambda (j) (line 'item j))]
    [else
     (case (string-ref s a)
       [(#\#)
        (cond
          [(single?) (line 'comment #f)]
          [(not (prefix "#+")) (text)]
          [(and (prefix "#+begin_") (fx> (word-end s (fx+ a 8) b) (fx+ a 8)))
           (line 'block (string-downcase (substring s (fx+ a 8) (word-end s (fx+ a 8) b))))]
          [(and (prefix "#+end_") (fx= (word-end s a b) (trim s a b)))
           (line 'end-block (string-downcase (substring s (fx+ a 6) (trim s a b))))]
          [(and (prefix "#+begin:") (fx< (blanks s (fx+ a 8) b) b)) (line 'dynamic-block #f)]
          [(and (prefix "#+end") (memv (fx- (trim s a b) a) '(5 6))
                (or (fx= (fx- (trim s a b) a) 5) (prefix "#+end:"))) (line 'end-dynamic (keyword-at s a b))]
          [(keyword-at s a b) => (lambda (k) (line 'keyword k))]
          [else (text)])]
       [(#\:)
        (let ([j (skip s (fx+ a 1) b label?)])
          (cond [(single?) (line 'fixed-width #f)]
                [(and (fx> j (fx+ a 1)) (at? s j b #\:) (fx= (blanks s (fx+ j 1) b) b))
                 (if (prefix ":end:") (line 'end-drawer #f) (line 'drawer (substring s (fx+ a 1) j)))]
                [else (text)]))]
       [(#\|) (line 'row #f)]
       [(#\+) (let ([end (trim s a b)])
                (if (and (prefix "+-") (at? s (fx- end 1) b #\+)
                         (fx= (skip s a end (lambda (c) (memv c '(#\+ #\-)))) end))
                    (line 'grid #f) (text)))]
       [(#\-) (if (and (prefix "-----") (fx= (skip s a b (lambda (c) (char=? c #\-))) (trim s a b)))
                  (line 'horizontal-rule #f) (text))]
       [(#\[) (let ([j (and (fx= indent 0) (prefix "[fn:") (skip s (fx+ a 4) b footnote-label?))])
                (if (and j (fx> j (fx+ a 4)) (at? s j b #\])) (line 'footnote-definition j) (text)))]
       [(#\%) (if (and (fx= indent 0) (prefix "%%(")) (line 'diary-sexp #f) (text))]
       [(#\\) (cond [(and (prefix "\\begin{") (environment-name s (fx+ a 7) b))
                     => (lambda (name) (line 'latex-environment name))]
                    [else (text)])]
       [(#\c #\C #\s #\S #\d #\D)
        (cond [(plan?) (line 'planning #f)]
              [(and (prefix "CLOCK:") (clock? s (blanks s (fx+ a 6) b) (trim s a b))) (line 'clock #f)]
              [else (text)])]
       [else (text)])]))

(define (lines-of s)
  (let ([n (string-length s)])
    (let loop ([start 0] [acc '()])
      (if (fx= start n)
          (list->vector (reverse acc))
          (let* ([lf (or (find-char s start n #\newline) n)]
                 [b (if (and (fx> lf start) (fx< lf n) (char=? (string-ref s (fx- lf 1)) #\return))
                        (fx- lf 1) lf)])
            (let indent ([i start] [col 0])
              (cond [(at? s i b #\space) (indent (fx+ i 1) (fx+ col 1))]
                    [(at? s i b #\tab) (indent (fx+ i 1) (fxand (fx+ col 8) -8))]
                    [else (loop (fxmin (fx+ lf 1) n) (cons (classify s start i b col) acc))])))))))

;; Each opener needs the nearest closer even when many openers share it.
(define (index-closers! s lines)
  (let ([blocks (string-table)] [environments (string-table)])
    (let loop ([i (fx- (vector-length lines) 1)] [drawer #f] [dynamic #f] [grid #f] [limit (vector-length lines)])
      (when (fx>= i 0)
        (let* ([l (vector-ref lines i)] [kind (line-kind l)] [data (line-data l)]
               [a (line-first l)] [b (trim s a (line-end l))])
          (when (and (fx> b a) (char=? (string-ref s (fx- b 1)) #\}))
            (let back ([j (fx- b 2)])
              (when (fx>= j (fx+ a 4))
                (cond [(prefix? s (fx- j 4) b "\\end{")
                       (hashtable-set! environments (string-downcase (substring s (fx+ j 1) (fx- b 1))) i)]
                      [(or (alphanumeric? (string-ref s j)) (char=? (string-ref s j) #\*)) (back (fx- j 1))]))))
          (case kind
            [(block) (line-close-set! l (hashtable-ref blocks data #f))]
            [(end-block) (hashtable-set! blocks data i)]
            [(latex-environment) (line-close-set! l (hashtable-ref environments (string-downcase data) #f))]
            [(drawer) (line-close-set! l drawer)]
            [(dynamic-block) (line-close-set! l dynamic)]
            [(grid) (line-close-set! l grid)])
          (when (and (line-close l) (fx>= (line-close l) limit)) (line-close-set! l #f))
          (loop (fx- i 1) (if (eq? kind 'end-drawer) i drawer)
            (if (eq? kind 'end-dynamic) i dynamic)
            (case kind [(row) grid] [(grid) (or grid i)] [else #f])
            (if (eq? kind 'headline) i limit)))))))
