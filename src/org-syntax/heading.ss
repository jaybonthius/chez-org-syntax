(define (priority-at s a b)
  (let loop ([i a])
    (and (fx< (fx+ i 3) b)
         (or (and (prefix? s i b "[#")
                  (let* ([k (fx+ i 2)] [c (string-ref s k)]
                         [end (if (letter? c) (fx+ k 1) (digits s k (fxmin b (fx+ k 2))))])
                    (and (fx> end k) (at? s end b #\])
                         (or (letter? c) (<= (string->number (substring s k end)) 64))
                         (make-range 'priority i (fx+ end 1)))))
             (loop (fx+ i 1))))))

(define (headline-tags s a b)
  (and (fx>= (fx- b a) 3) (at? s (fx- b 1) b #\:)
       (let loop ([i (fx- b 2)] [z (fx- b 1)] [tags '()])
         (and (fx>= i a)
              (let ([c (string-ref s i)])
                (cond
                  [(char=? c #\:)
                   (let ([tags (cons (make-range 'tag (fx+ i 1) z) tags)])
                     (if (or (fx= i a) (blank? (string-ref s (fx- i 1))))
                         (cons (make-range 'tags i b) tags)
                         (loop (fx- i 1) i tags)))]
                  [(or (alphanumeric? c) (memv c '(#\_ #\@ #\# #\%))) (loop (fx- i 1) z tags)]
                  [else #f]))))))

(define (headline s settings l end children)
  (let* ([a (line-start l)] [b (line-end l)] [level (line-data l)]
         [stars (make-range 'stars a (fx+ a level))]
         [word (blanks s (range-end stars) b)] [finish (word-end s word b)]
         [state (and (or (fx= finish b) (at? s finish b #\space))
                     (hashtable-ref (settings-states settings) (substring s word finish) #f))]
         [todo (and state (make-range 'todo word finish))]
         [start (if state (blanks s finish b) word)]
         [tags (headline-tags s start (trim s start b))]
         [right (if tags (range-start (car tags)) b)]
         [priority (priority-at s start right)]
         [p (if priority (blanks s (range-end priority) right) start)]
         [comment (and (fx<= (fx+ p 7) right) (string=? (substring s p (fx+ p 7)) "COMMENT")
                       (or (fx= (fx+ p 7) right) (at? s (fx+ p 7) right #\space))
                       (make-range 'comment p (fx+ p 7)))]
         [left (if comment (blanks s (range-end comment) right) p)]
         [title-end (let loop ([i (trim s left right)])
                      (if (and (fx> i left) (char=? (string-ref s (fx- i 1)) #\return))
                          (loop (trim s left (fx- i 1))) i))]
         [title (make-range 'title left title-end)])
    (node 'headline a end
      (append (objects s settings left (range-end title) 'title) children)
      (cons* stars
        (and priority (make-range 'priority-open (range-start priority) (fx+ (range-start priority) 2)))
        (and priority (make-range 'priority-close (fx- (range-end priority) 1) (range-end priority)))
        (if tags
            (cons (make-range 'tag-separator (range-start (car tags)) (fx+ (range-start (car tags)) 1))
              (map (lambda (tag) (make-range 'tag-separator (range-end tag) (fx+ (range-end tag) 1))) (cdr tags)))
            '()))
      (cons* (make-range 'line a b) stars todo priority comment title (or tags '()))
      (list (cons 'level level) (cons 'todo-type state)
        (cons 'priority (and priority
                         (let* ([k (fx+ (range-start priority) 2)] [c (string-ref s k)])
                           (if (letter? c) (char->integer c)
                               (string->number (substring s k (fx- (range-end priority) 1)))))))))))
