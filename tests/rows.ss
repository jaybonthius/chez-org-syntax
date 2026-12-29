(define (parts text node)
  (define (part key)
    (let ([p (org-part node key)])
      (and p (substring text (org-start p) (org-end p)))))
  (define (property key)
    (let ([x (org-property node key)]) (if (symbol? x) (symbol->string x) x)))
  (case (org-kind node)
    [(headline)
     (let ([tags (filter (lambda (p) (eq? (org-kind p) 'tag)) (vector->list (org-parts node)))])
       (list (property 'level) (part 'todo) (property 'todo-type) (property 'priority)
         (part 'title) (and (pair? tags) (map (lambda (p) (substring text (org-start p) (org-end p))) tags))))]
    [(link) (list (property 'format) (property 'type) (property 'path))]
    [(item) (list (part 'bullet) (property 'checkbox) (property 'counter))]
    [(src-block) (list (part 'language) (part 'switches) (part 'parameters))]
    [(timestamp) (map property '(type year month day hour minute))]
    [(plain-list table table-row) (list (property 'type))]
    [(node-property) (list (part 'key) (part 'value))]
    [(citation-reference) (list (part 'key))]
    [else '()]))

(define (rows text tree)
  (define result '())
  (define (blank? i) (memv (string-ref text i) '(#\space #\tab #\return #\newline)))
  (define (visit node)
    (let* ([start (org-start node)]
           [b (let trim ([i (org-end node)])
                (if (and (> i start) (blank? (- i 1))) (trim (- i 1)) i))]
           [a (let trim ([i start]) (if (and (< i b) (blank? i)) (trim (+ i 1)) i))])
      (set! result (cons (cons* (symbol->string (org-kind node)) a b (parts text node)) result)))
    (unless (memq (org-kind node) '(planning clock))
      (vector-for-each visit (org-children node))))
  (vector-for-each visit (org-children tree))
  (sort (lambda (a b)
          (or (< (cadr a) (cadr b))
              (and (= (cadr a) (cadr b))
                   (or (< (caddr a) (caddr b))
                       (and (= (caddr a) (caddr b)) (string<? (car a) (car b)))))))
        result))
