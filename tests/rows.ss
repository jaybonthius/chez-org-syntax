(define (node-id node) (list (symbol->string (org-kind node)) (org-start node) (org-end node)))

(define (modifier-parts value)
  (if value
      (let* ([i (let start ([i 0]) (if (char-numeric? (string-ref value i)) i (start (+ i 1))))]
             [j (let end ([j i]) (if (char-numeric? (string-ref value j)) (end (+ j 1)) j))])
        (list (case (substring value 0 i)
                [("+") "cumulate"] [("++") "catch-up"] [(".+") "restart"] [("-") "all"] [("--") "first"])
              (string->number (substring value i j))
              (case (string-ref value j)
                [(#\h) "hour"] [(#\d) "day"] [(#\w) "week"] [(#\m) "month"] [(#\y) "year"])))
      '(#f #f #f)))

(define (parts text node)
  ;; The reference buffer uses LF. Only field values, never offsets, use
  ;; its newline convention.
  (define (slice p)
    (let ([start (org-start p)] [end (org-end p)])
      (call-with-string-output-port
        (lambda (out)
          (do ([i start (+ i 1)]) ((= i end))
            (unless (and (char=? (string-ref text i) #\return) (< (+ i 1) end)
                         (char=? (string-ref text (+ i 1)) #\newline))
              (put-char out (string-ref text i))))))))
  (define (part key) (let ([p (org-part node key)]) (and p (slice p))))
  (define (all key)
    (map slice (filter (lambda (p) (eq? (org-kind p) key)) (vector->list (org-parts node)))))
  (define (property key)
    (let ([x (org-property node key)]) (if (symbol? x) (symbol->string x) x)))
  (define (date n)
    (and n (memq n (vector->list (org-children node))) (append (node-id n) (parts text n))))
  (define (end-date)
    (let* ([dates (all 'date)] [times (all 'time)]
           [d (and (pair? dates) (car (last-pair dates)))]
           [t (and (pair? times) (car (last-pair times)))])
      (list (and d (string->number (substring d 0 4))) (and d (string->number (substring d 5 7)))
            (and d (string->number (substring d 8 10)))
            (and t (string->number (substring t 0 (- (string-length t) 3))))
            (and t (string->number (substring t (- (string-length t) 2) (string-length t)))))))
  (case (org-kind node)
    [(headline)
     (let ([tags (all 'tag)])
       (list (property 'level) (part 'todo) (property 'todo-type) (property 'priority)
         (part 'title) (and (pair? tags) tags)))]
    [(link) (map property '(format type path search))]
    [(item) (list (part 'bullet) (property 'checkbox) (property 'counter) (part 'tag))]
    [(src-block) (map part '(language switches parameters))]
    [(example-block) (list (part 'switches))]
    [(export-block) (list (and (part 'backend) (string-upcase (part 'backend))))]
    [(inline-src-block) (map part '(language parameters body))]
    [(inline-babel-call babel-call)
     (map (lambda (key) (let ([x (part key)]) (and x (not (string=? x "")) x)))
       '(name inside-header arguments end-header))]
    [(timestamp) (append (map property '(type year month day hour minute)) (end-date)
                         (modifier-parts (part 'repeater)) (modifier-parts (part 'delay)))]
    [(clock) (let ([children (org-children node)])
               (list (part 'duration) (and (> (vector-length children) 0) (date (vector-ref children 0)))))]
    [(planning) (map (lambda (key) (date (property key))) '(scheduled deadline closed))]
    [(plain-list table table-row) (list (property 'type))]
    [(node-property) (map part '(key value))]
    [(citation-reference) (list (part 'key))]
    [(footnote-definition footnote-reference) (list (part 'label))]
    [(entity) (list (part 'name))]
    [(target radio-target code verbatim) (list (part 'value))]
    [(statistics-cookie latex-fragment) (list (slice node))]
    [(export-snippet) (map part '(backend value))]
    [else '()]))

(define (rows text tree)
  (define result '())
  (define (visit parent)
    (let ([id (node-id parent)])
      (vector-for-each
        (lambda (node)
          (set! result (cons (append (node-id node) (cons id (parts text node))) result))
          (unless (memq (org-kind node) '(planning clock)) (visit node)))
        (org-children parent))))
  (visit tree)
  (sort (lambda (a b)
          (or (< (cadr a) (cadr b))
              (and (= (cadr a) (cadr b))
                   (or (< (caddr a) (caddr b))
                       (and (= (caddr a) (caddr b)) (string<? (car a) (car b)))))))
        result))
