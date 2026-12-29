(define (parse-document s defaults extra-types)
  (define lines (lines-of s))
  (define count (vector-length lines))
  (define declarations '())
  (define (line i) (vector-ref lines i))
  (define (bol i) (if (fx= i count) (string-length s) (line-start (line i))))
  (define (kind i) (line-kind (line i)))
  (define (indent i) (line-indent (line i)))
  (define (data i) (line-data (line i)))
  (define (blank-line? i) (eq? (kind i) 'blank))
  (define (run i end pred)
    (if (and (fx< i end) (pred i)) (run (fx+ i 1) end pred) i))
  (define (close i end)
    (let ([j (line-close (line i))]) (and j (fx< j end) j)))
  (define (interrupt? i end)
    (case (kind i)
      [(text) (and (fx= (fx- (line-end (line i)) (bol i)) 1) (at? s (bol i) (line-end (line i)) #\*))]
      [(end-dynamic) (data i)]
      [(keyword) (let ([key (data i)])
                   (or (keyword-option key)
                       (not (find-char s (line-first (line i)) (keyword-key-end key) #\[))))]
      [(end-drawer end-block planning) #f]
      [(drawer block latex-environment grid) (close i end)]
      [else #t]))
  (define (affiliated? i) (and (eq? (kind i) 'keyword) (keyword-affiliated? (data i))))
  (define (parse settings)
    (define (inline a b context) (objects s settings a b context))
    (define (paragraph i a end floor)
      (let* ([j (run (fx+ i 1) end (lambda (k) (and (fx> (indent k) floor) (not (interrupt? k end)))))]
             [b (bol j)])
        (values (node 'paragraph a b (inline a b 'paragraph)) j)))
    (define (keyword-node i attached?)
      (let* ([l (line i)] [k (data i)] [name (keyword-name k)] [a (line-first l)]
             [start (keyword-value k)] [end (trim s start (line-end l))]
             [caption? (and attached? (string=? name "CAPTION"))]
             [option (keyword-option k)] [key (make-range 'key (fx+ a 2) (keyword-key-end k))]
             [call? (string=? name "CALL")])
        (when (member name '("TODO" "SEQ_TODO" "TYP_TODO" "LINK"))
          (set! declarations (cons l declarations)))
        (node (if call? 'babel-call 'keyword) (bol i) (bol (fx+ i 1))
          (if caption?
              (append (if option (inline (range-start option) (range-end option) 'caption) '())
                      (inline start end 'caption)) '())
          (if option
              (list (make-range 'open a (range-start option))
                    (make-range 'close (range-end option) (fx+ (range-end option) 2)))
              (list (make-range 'prefix a (fx+ (keyword-key-end k) 1))))
          (cons* key option (make-range 'value start end) (if call? (call-parts s start end) '()))
          (list (cons 'key name) (cons 'affiliated? attached?)))))
    (define (attach keywords host)
      (if (null? keywords) host
          (make-org-node (range-kind host) (range-start (car keywords)) (range-end host)
            (freeze (append keywords (vector->list (org-node-children host))))
            (org-node-markup host) (org-node-parts host) (org-node-properties host))))
    (define (properties i end)
      (let loop ([i i] [acc '()])
        (cond [(fx= i end) (reverse acc)]
              [(property-parts s (line i))
               => (lambda (parts)
                    (let* ([key (car parts)] [prefix (make-range 'prefix (line-first (line i)) (fx+ (range-end key) 1))])
                      (loop (fx+ i 1) (cons (node 'node-property (bol i) (bol (fx+ i 1)) '() (list prefix) parts) acc))))]
              [else #f])))
    (define (escaped-commas opener j close)
      (let loop ([i (fx- j 1)] [marks (list close)])
        (if (fx<= i opener) marks
            (let* ([l (line i)] [p (line-first l)] [b (line-end l)]
                   [k (skip s p b (lambda (c) (char=? c #\,)))])
              (loop (fx- i 1)
                (if (and (fx> k p) (or (at? s k b #\*) (prefix? s k b "#+")))
                    (cons (make-range 'escape p (fx+ p 1)) marks) marks))))))
    (define (grid-marks i j)
      (let loop ([k i] [marks '()])
        (if (fx> k j) (reverse marks)
            (let* ([l (line k)] [a (line-first l)] [b (line-end l)])
              (if (eq? (kind k) 'grid)
                  (loop (fx+ k 1) (cons (make-range 'rule a (trim s a b)) marks))
                  (let bars ([p a] [marks marks])
                    (cond [(find-char s p b #\|)
                           => (lambda (z) (bars (fx+ z 1) (cons (make-range 'bar z (fx+ z 1)) marks)))]
                          [else (loop (fx+ k 1) marks)])))))))
    (define (container i j property?)
      (let* ([l (line i)] [name (data i)] [a (bol i)] [b (bol (fx+ j 1))]
             [props (and property? (eq? (kind i) 'drawer) (string-ci=? name "properties")
                         (properties (fx+ i 1) j))]
             [type (case (kind i)
                     [(drawer) (if props 'property-drawer 'drawer)]
                     [(block) (case name
                               [("src") 'src-block] [("example") 'example-block]
                               [("export") 'export-block] [("comment") 'comment-block]
                               [("verse") 'verse-block] [("quote") 'quote-block]
                               [("center") 'center-block] [else 'special-block])]
                     [else (kind i)])]
             [env? (eq? type 'latex-environment)]
             [start (if env? (fx+ (line-first l) 8 (string-length name)) (bol (fx+ i 1)))]
             [end (if env? (fx- (trim s (bol j) (line-end (line j))) 6 (string-length name)) (bol j))]
             [open (make-range 'open a start)] [close (make-range 'close end (line-end (line j)))]
             [parts (case (kind i)
                      [(block dynamic-block) (block-parts s l type)]
                      [else (let ([p (fx+ (line-first l) (if env? 7 1))])
                              (list (make-range 'name p (fx+ p (string-length name)))))])]
             [children (case type
                         [(property-drawer) props]
                         [(quote-block center-block special-block dynamic-block drawer)
                          (body (fx+ i 1) j)]
                         [(verse-block) (inline start end 'verse)]
                         [else '()])])
        (node type a b children
          (if (memq type '(src-block example-block export-block))
              (cons open (escaped-commas i j close)) (list open close))
          (cons* open (make-range 'body start end) close parts))))
    (define (row i)
      (let* ([l (line i)] [a (line-first l)] [end (line-end l)] [b (bol (fx+ i 1))])
        (if (prefix? s a end "|-")
            (node 'table-row (bol i) b '() (list (make-range 'rule a end)) '() '((type . rule)))
            (let loop ([bar a] [cells '()] [marks '()])
              (let* ([marks (cons (make-range 'bar bar (fx+ bar 1)) marks)]
                     [p (fx+ bar 1)] [q (or (find-char s p end #\|) end)]
                     [start (blanks s p q)] [z (trim s start q)]
                     [cells (if (and (fx= q end) (fx= start end)) cells
                                (cons (node 'table-cell p (if (fx= q end) z q) (inline start z 'cell) '()
                                        (list (make-range 'value start z))) cells))])
                (if (fx= q end)
                    (node 'table-row (bol i) b (reverse cells) (reverse marks) '() '((type . standard)))
                    (loop q cells marks)))))))
    (define (table i end floor)
      (let* ([j (run i end (lambda (k) (and (eq? (kind k) 'row) (fx> (indent k) floor))))]
             [k (run j end (lambda (k) (and (eq? (kind k) 'keyword) (fx> (indent k) floor)
                                            (string=? (keyword-name (data k)) "TBLFM")
                                            (at? s (fx+ (keyword-key-end (data k)) 1) (line-end (line k)) #\space))))])
        (values (node 'table (bol i) (bol k)
                  (let rows ([l i]) (if (fx= l j) '() (cons (row l) (rows (fx+ l 1)))))
                  (list (between 'formula (bol j) (bol k)))
                  (let formulas ([l j])
                    (if (fx= l k) '() (cons (make-range 'formula (keyword-value (data l)) (line-end (line l)))
                                        (formulas (fx+ l 1)))))
                  '((type . org))) k)))
    (define (item-body i p end floor)
      (let-values ([(first next) (if (fx< p (line-end (line i))) (paragraph i p end floor)
                                     (values #f (fx+ i 1)))])
        (let-values ([(rest j) (elements next end floor #f)])
          (values (if first (cons first rest) rest) j))))
    (define (item i end)
      (let* ([l (line i)] [a (line-first l)] [b (line-end l)] [bullet (make-range 'bullet a (data i))]
             [start (blanks s (data i) b)] [counter (item-counter s start b)]
             [start (if counter (blanks s (range-end counter) b) start)]
             [box (item-box s start b)] [start (if box (blanks s (range-end box) b) start)]
             [sep (and (not (digit? (string-ref s a))) (description-end s start b))]
             [tag (and sep (make-range 'tag start (trim s start sep)))]
             [divider (and sep (make-range 'separator sep (fx+ sep 2)))]
             [p (if sep (blanks s (fx+ sep 2) b) start)]
             [state (and box (case (string-ref s (fx+ (range-start box) 1))
                               [(#\X) 'on] [(#\space) 'off] [(#\-) 'trans] [else #f]))])
        (let-values ([(children j) (item-body i p end (indent i))])
          (values (node 'item (bol i) (bol j)
                    (if tag (append (inline start (range-end tag) 'tag) children) children)
                    (list bullet counter box divider)
                    (list bullet counter box tag divider (make-range 'body p (bol j)))
                    (list (cons 'checkbox state) (cons 'counter (counter-value s counter)))) j))))
    (define (plain-list i end)
      (let loop ([k i] [acc '()])
        (let-values ([(child j) (item k end)])
          (let* ([items (cons child acc)] [next (if (and (fx< j end) (blank-line? j)) (fx+ j 1) j)])
            (if (and (fx< next end) (eq? (kind next) 'item) (fx= (indent next) (indent i)))
                (loop next items)
                (let* ([children (reverse items)]
                       [type (cond [(digit? (string-ref s (line-first (line i)))) 'ordered]
                                   [(org-part (car children) 'tag) 'descriptive]
                                   [else 'unordered])])
                  (values (node 'plain-list (bol i) (bol j) children '() '() (list (cons 'type type))) j)))))))
    (define (footnote i end)
      (let* ([a (bol i)] [label (make-range 'label (fx+ a 4) (data i))]
             [p (blanks s (fx+ (data i) 1) (line-end (line i)))]
             [bound (run (fx+ i 1) end
                      (lambda (k) (not (or (eq? (kind k) 'footnote-definition)
                                           (and (blank-line? k) (blank-line? (fx- k 1)))))))])
        (let-values ([(children j) (item-body i p bound -1)])
          (values (node 'footnote-definition a (bol j) children
                    (list (make-range 'prefix a (fx+ (data i) 1)))
                    (list label (make-range 'body p (bol j)))) j))))
    (define (single i end floor state)
      (define l (line i))
      (define a (line-first l))
      (define b (line-end l))
      (define next (fx+ i 1))
      (define (one n) (values n next))
      (case (kind i)
        [(row) (table i end floor)]
        [(grid) (cond [(close i end) => (lambda (j)
                                         (values (node 'table (bol i) (bol (fx+ j 1)) '() (grid-marks i j) '() '((type . table.el))) (fx+ j 1)))]
                      [else (paragraph i (bol i) end floor)])]
        [(item) (plain-list i end)]
        [(footnote-definition) (footnote i end)]
        [(block drawer latex-environment dynamic-block)
         (cond [(close i end) => (lambda (j) (values (container i j state) (fx+ j 1)))]
               [else (paragraph i (bol i) end floor)])]
        [(keyword end-dynamic)
         (let ([key (data i)])
           (if (and key (or (not (keyword-option key))
                            (fx>= (word-end s a b) (range-end (keyword-option key)))))
               (one (keyword-node i #f)) (paragraph i (bol i) end floor)))]
        [(comment fixed-width)
         (let loop ([k i] [marks '()])
           (if (and (fx< k end) (eq? (kind k) (kind i)) (fx> (indent k) floor))
               (let ([start (line-first (line k))])
                 (loop (fx+ k 1) (cons (make-range 'prefix start (fx+ start 1)) marks)))
               (values (node (kind i) (bol i) (bol k) '() (reverse marks) '()) k)))]
        [(horizontal-rule) (one (node 'horizontal-rule (bol i) (bol next) '() (list (make-range 'rule a (trim s a b))) '()))]
        [(diary-sexp) (one (node 'diary-sexp (bol i) (bol next) '() (list (make-range 'prefix a (fx+ a 2)))
                                  (list (make-range 'body (fx+ a 2) b))))]
        [(planning clock)
         (if (or (eq? (kind i) 'clock) (eq? state 'heading))
             (one (planning-line s (kind i) (bol i) a b (bol next)))
             (paragraph i (bol i) end floor))]
        [else (paragraph i (bol i) end floor)]))
    (define (elements start end floor state)
      (define (orphaned i post acc)
        (if (fx= i post) acc
            (let-values ([(child j) (single i post floor #f)])
              (orphaned j post (cons child acc)))))
      (define (with-keywords i post host)
        (let collect ([j i] [acc '()])
          (if (fx= j post) (attach (reverse acc) host)
              (collect (fx+ j 1) (cons (keyword-node j #t) acc)))))
      (let loop ([i start] [state state] [acc '()])
        (let ([k (if (fx< floor 0) (run i end blank-line?)
                     (if (and (fx< i end) (blank-line? i)) (fx+ i 1) i))])
          (if (or (fx>= k end) (blank-line? k) (fx<= (indent k) floor))
              (values (reverse acc) i)
              (let* ([post (run k end (lambda (j) (and (affiliated? j) (fx> (indent j) floor))))]
                     [state (and (fx= k post) (or (fx= i k) (eq? state 'file)) state)])
                (if (or (fx>= post end) (fx<= (indent post) floor)
                        (and (fx< k post) (memq (kind post) '(comment clock blank))))
                    (loop post #f (orphaned k post acc))
                    (let-values ([(child j) (single post end floor state)])
                      (loop j (case (range-kind child)
                                [(planning) 'planned]
                                [(comment) (and (eq? state 'file) 'file)]
                                [else #f])
                            (cons (if (fx= k post) child (with-keywords k post child)) acc)))))))))
    (define (body i end)
      (let-values ([(children next) (elements i end -1 #f)]) children))
    (define (section i end state)
      (let-values ([(children next) (elements i end -1 state)])
        (if (null? children) '()
            (list (node 'section (range-start (car children)) (bol end) children)))))
    (define (next-head i) (run i count (lambda (j) (not (eq? (kind j) 'headline)))))
    (define (headings i level)
      (let loop ([i i] [acc '()])
        (if (or (fx= i count) (fx<= (data i) level)) (values (reverse acc) i)
            (let* ([start (fx+ i 1)] [next (next-head start)] [prefix (section start next 'heading)])
              (let-values ([(nested j) (headings next (data i))])
                (loop j (cons (headline s settings (line i) (bol j) (append prefix nested)) acc)))))))
    (let* ([first (next-head 0)] [prefix (section 0 first 'file)])
      (let-values ([(children j) (headings first 0)])
        (node 'org-data 0 (string-length s) (append prefix children) '() '()
          (list (cons 'todo-words (settings-todo-words settings)) (cons 'done-words (settings-done-words settings)))))))
  (index-closers! s lines)
  ;; Only the element walk knows which declarations lie outside literal
  ;; blocks. A closing line beyond an enclosing element cannot hide them.
  (let* ([base (file-settings s '() defaults extra-types)] [initial (parse base)]
         [settings (if (null? declarations) base (file-settings s (reverse declarations) defaults extra-types))]
         [tree (if (eq? base settings) initial (parse settings))]
         [radio (radio-settings s tree settings)])
    (if radio (parse radio) tree)))
