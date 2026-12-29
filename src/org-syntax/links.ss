(define (scheme-char? c) (or (label? c) (memv c '(#\+ #\.))))

(define (known-type? settings name)
  (hashtable-ref (settings-types settings) (string-downcase name) #f))

(define (matching-starts s from colon index)
  (let loop ([i (fx- colon 1)] [branch index] [matches '()])
    (let ([child (and (fx>= i from)
                      (hashtable-ref (type-branch-edges branch) (char-downcase (string-ref s i)) #f))])
      (if child
          (loop (fx- i 1) child (if (type-branch-terminal? child) (cons i matches) matches))
          matches))))

(define (link-colon s a end settings)
  (let ([i (skip s a end scheme-char?)])
    (and (fx> i a) (at? s i end #\:) (known-type? settings (substring s a i)) i)))

(define (plain-end s start end)
  (let loop ([i start] [stack '()] [last start])
    (if (fx= i end) last
        (let ([c (string-ref s i)] [j (fx+ i 1)])
          (cond
            [(or (char-whitespace? c) (memv c '(#\< #\>))) last]
            [(memv c '(#\( #\[))
             (if (and (pair? stack) (pair? (cdr stack))) last
                 (loop j (cons (if (char=? c #\() #\) #\]) stack) last))]
            [(memv c '(#\) #\]))
             (if (and (pair? stack) (char=? c (car stack)))
                 (loop j (cdr stack) (if (null? (cdr stack)) j last)) last)]
            [else (loop j stack
                    (if (and (null? stack) (or (word-character? c) (memv c '(#\- #\/)))) j last))])))))

(define (bracket-target-end s start end)
  (let loop ([i start])
    (and (fx< i end)
         (case (string-ref s i)
           [(#\[) #f]
           [(#\]) (and (fx> i start) i)]
           [(#\\) (loop (fx+ i 2))]
           [else (loop (fx+ i 1))]))))

(define (link-address s a b format)
  (call-with-string-output-port
    (lambda (p)
      (let loop ([i a])
        (when (fx< i b)
          (let ([c (string-ref s i)] [j (fx+ i 1)])
            (cond
              [(and (char=? c #\\) (eq? format 'bracket))
               (let* ([k (skip s j b (lambda (c) (char=? c #\\)))]
                      [escape? (or (fx= k b) (memv (string-ref s k) '(#\[ #\])))])
                 (put-string p s i (if escape? (fxsrl (fx- k i) 1) (fx- k i)))
                 (loop k))]
              [(and (space? c) (memq format '(bracket angle)))
               (let* ([end (blanks s i b)] [next (skip s end b space?)])
                 (cond [(fx= end next) (put-string p s i (fx- end i))]
                       [(eq? format 'bracket) (put-char p #\space)])
                 (loop next))]
              [else (put-char p c) (loop j)])))))))

(define (url-encode s)
  (call-with-string-output-port
    (lambda (out)
      (let ([v (string->utf8 s)])
        (do ([i 0 (fx+ i 1)]) ((fx= i (bytevector-length v)))
          (let* ([b (bytevector-u8-ref v i)] [c (integer->char b)])
            (if (or (letter? c) (digit? c) (memv c '(#\. #\- #\_ #\~)))
                (write-char c out) (fprintf out "%~2,'0X" b))))))))

(define (expand-link pattern suffix)
  (let ([n (string-length pattern)])
    (let loop ([i 0])
      (cond [(fx>= (fx+ i 1) n) (string-append pattern suffix)]
            [(or (prefix? pattern i n "%s") (prefix? pattern i n "%h"))
             (string-append (substring pattern 0 i)
               (if (prefix? pattern i n "%h") (url-encode suffix) suffix)
               (substring pattern (fx+ i 2) n))]
            [else (loop (fx+ i 1))]))))

(define (file-properties address start)
  (let* ([n (string-length address)] [a (if (prefix? address start n "///") (fx+ start 2) start)]
         [j (let loop ([i a])
              (cond [(fx>= i n) n] [(prefix? address i n "::") i] [else (loop (fx+ i 1))]))])
    (list (cons 'type "file") (cons 'path (substring address a j))
          (cons 'search (and (fx< j n) (substring address (fx+ j 2) n))))))

(define (link-properties address types)
  (let* ([n (string-length address)] [colon (find-char address 0 n #\:)]
         [type (and colon (substring address 0 colon))])
    (cond
      [(or (at? address 0 n #\/) (prefix? address 0 n "~/") (prefix? address 0 n "./")
           (prefix? address 0 n "../")) (file-properties address 0)]
      [(and type (hashtable-ref types (string-downcase type) #f))
       (if (member (string-downcase type) '("file" "file+sys" "file+emacs"))
           (file-properties address (fx+ colon 1))
           (list (cons 'type type) (cons 'path (substring address (fx+ colon 1) n))))]
      [(at? address 0 n #\#) (list (cons 'type "custom-id") (cons 'path (substring address 1 n)))]
      [(and (at? address 0 n #\() (at? address (fx- n 1) n #\)))
       (list (cons 'type "coderef") (cons 'path (substring address 1 (fx- n 1))))]
      [else (list (cons 'type "fuzzy") (cons 'path address))])))

;; A file can repeat a short abbreviation for an arbitrarily long address.
(define (abbreviated-properties pattern suffix types)
  (map (lambda (key)
         (cons key (lambda ()
                     (let ([entry (assq key (link-properties (expand-link pattern suffix) types))])
                       (and entry (cdr entry) (string->immutable-string (cdr entry)))))))
       '(type path search)))

(define (link-node s settings format i end a b description children)
  (let* ([address (link-address s a b format)] [n (string-length address)]
         [colon (find-char address 0 n #\:)]
         [pattern (and colon (eq? format 'bracket)
                       (hashtable-ref (settings-abbreviations settings) (substring address 0 colon) #f))]
         [props (cond [(eq? format 'radio) (list (cons 'type "radio") (cons 'path address))]
                      [pattern (abbreviated-properties pattern (substring address (fx+ colon (if (prefix? address colon n "::") 2 1)) n)
                                 (settings-types settings))]
                      [else (link-properties address (settings-types settings))])])
    (node 'link i end children
      (list (between 'open i a) (and description (between 'separator b (range-start description)))
            (between 'close (if description (range-end description) b) end))
      (list (make-range 'address a b) description)
      (cons (cons 'format (if (eq? format 'radio) 'plain format)) props))))

(define-record-type branch
  (sealed #t)
  (fields edges (mutable fallback) (mutable length)))

(define (radio-word? c)
  (and (alphanumeric? c)
       (not (or (char<=? #\x3040 c #\x30ff) (char<=? #\x3400 c #\x9fff)
                (char<=? #\xf900 c #\xfaff) (char<=? #\x20000 c #\x323af)))))

(define (radio-tokens s a b proc)
  (let loop ([i b])
    (when (fx> i a)
      (let* ([k (fx- i 1)] [c (string-ref s k)]
             [pred (cond [(char-whitespace? c) char-whitespace?] [(radio-word? c) radio-word?] [else #f])]
             [j (let back ([j k]) (if (and pred (fx> j a) (pred (string-ref s (fx- j 1)))) (back (fx- j 1)) j))])
        (proc (if (char-whitespace? c) " " (string-foldcase (substring s j i))) j i)
        (loop j)))))

;; Matching backwards makes the longest match at each starting position
;; available without trying every target again at each word boundary.
(define (radio-matches s targets)
  ;; A fallback chain can be long. Hash a token's text once, not at each
  ;; branch the same token visits.
  (define vocabulary (string-table))
  (define root (make-branch (make-eqv-hashtable 1) #f 0))
  (define (token! word)
    (or (hashtable-ref vocabulary word #f)
        (let ([id (hashtable-size vocabulary)])
          (hashtable-set! vocabulary word id)
          id)))
  (define matches (make-eqv-hashtable))
  (define (advance state id)
    (or (hashtable-ref (branch-edges state) id #f)
        (and (branch-fallback state) (advance (branch-fallback state) id)) root))
  (define (insert! r)
    (let ([state root] [length 0])
      (radio-tokens s (range-start r) (range-end r)
        (lambda (word a b)
          (let ([edges (branch-edges state)] [id (token! word)])
            (set! state (or (hashtable-ref edges id #f)
                            (let ([new (make-branch (make-eqv-hashtable 1) #f 0)])
                              (hashtable-set! edges id new) new)))
            (set! length (fx+ length 1)))))
      (branch-length-set! state length)))
  (for-each insert! targets)
  (let levels ([level (list root)])
    (unless (null? level)
      (let ([next '()])
        (for-each
          (lambda (state)
            (let-values ([(keys children) (hashtable-entries (branch-edges state))])
              (vector-for-each
                (lambda (key child)
                  (let ([fallback (if (eq? state root) root (advance (branch-fallback state) key))])
                    (branch-fallback-set! child fallback)
                    (when (fx= (branch-length child) 0) (branch-length-set! child (branch-length fallback)))
                    (set! next (cons child next)))) keys children))) level)
        (levels next))))
  (let ([state root] [k 0] [ends (make-fxvector (string-length s))])
    (radio-tokens s 0 (string-length s)
      (lambda (key a b)
        (fxvector-set! ends k b)
        (set! k (fx+ k 1))
        (let ([id (hashtable-ref vocabulary key #f)])
          (set! state (if id (advance state id) root)))
        (when (fx> (branch-length state) 0)
          (hashtable-set! matches a (fxvector-ref ends (fx- k (branch-length state))))))))
  matches)

(define (radio-settings s tree config)
  (let ([targets '()])
    (let walk ([node tree])
      (if (eq? (range-kind node) 'radio-target)
          (set! targets (cons (org-part node 'value) targets))
          (vector-for-each walk (org-node-children node))))
    (and (pair? targets)
         (make-settings (settings-todo-words config) (settings-done-words config)
           (settings-states config) (settings-types config) (settings-suffixes config) (settings-abbreviations config)
           (radio-matches s targets)))))
