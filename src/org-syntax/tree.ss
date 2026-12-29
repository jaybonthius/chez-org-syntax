(define-record-type range
  (fields kind start end))

(define-record-type org-node
  (parent range) (sealed #t)
  (fields children markup parts properties))

(define (check-node who node)
  (unless (org-node? node) (assertion-violation who "expected an Org node" node)))

(define (check-range who r)
  (unless (range? r) (assertion-violation who "expected a source range" r)))

(define (org-kind r) (check-range 'org-kind r) (range-kind r))
(define (org-start r) (check-range 'org-start r) (range-start r))
(define (org-end r) (check-range 'org-end r) (range-end r))
(define (org-children node) (check-node 'org-children node) (org-node-children node))
(define (org-markup node) (check-node 'org-markup node) (org-node-markup node))
(define (org-parts node) (check-node 'org-parts node) (org-node-parts node))

(define (freeze xs)
  (if (null? xs) (immutable-vector) (vector->immutable-vector (list->vector xs))))

(define (ranges xs)
  (freeze (filter values xs)))

(define node
  (case-lambda
    [(kind a b) (node kind a b '())]
    [(kind a b children) (node kind a b children '() '())]
    [(kind a b children markup parts) (node kind a b children markup parts '())]
    [(kind a b children markup parts properties)
     (make-org-node kind a b (freeze children) (ranges markup) (ranges parts) properties)]))

(define (org-contents node)
  (check-node 'org-contents node)
  (let ([v (org-node-markup node)])
    (let loop ([i 0] [start (range-start node)] [acc '()])
      (let* ([r (and (fx< i (vector-length v)) (vector-ref v i))]
             [end (if r (range-start r) (range-end node))]
             [acc (if (fx< start end) (cons (make-range 'content start end) acc) acc)])
        (if r (loop (fx+ i 1) (range-end r) acc) (freeze (reverse acc)))))))

(define (org-part node name)
  (check-node 'org-part node)
  (unless (symbol? name) (assertion-violation 'org-part "expected a symbol" name))
  (let ([v (org-node-parts node)])
    (let loop ([i 0])
      (and (fx< i (vector-length v))
           (let ([p (vector-ref v i)])
             (if (eq? name (range-kind p)) p (loop (fx+ i 1))))))))

(define (org-property node name)
  (check-node 'org-property node)
  (unless (symbol? name) (assertion-violation 'org-property "expected a symbol" name))
  (let ([entry (assq name (org-node-properties node))])
    (and entry (let ([x (cdr entry)])
                 (cond [(string? x) (string->immutable-string x)]
                       [(procedure? x) (x)]
                       [else x])))))

(define (org-path-at node offset)
  (check-node 'org-path-at node)
  (unless (and (integer? offset) (exact? offset) (>= offset 0))
    (assertion-violation 'org-path-at "expected a nonnegative exact integer" offset))
  (let descend ([node node] [path '()])
    (if (<= (range-start node) offset (- (range-end node) 1))
        (let ([v (org-node-children node)] [path (cons node path)])
          (let search ([lo 0] [hi (vector-length v)])
            (if (fx= lo hi)
                (freeze path)
                (let* ([mid (fxsrl (fx+ lo hi) 1)] [child (vector-ref v mid)])
                  (cond [(< offset (range-start child)) (search lo mid)]
                        [(>= offset (range-end child)) (search (fx+ mid 1) hi)]
                        [else (descend child path)])))))
        (immutable-vector))))
