(define (date-at? s i end)
  (and (fx< (fx+ i 10) end) (memv (string-ref s (fx+ i 10)) '(#\space #\] #\>))
       (fx= (digits s i (fx+ i 4)) (fx+ i 4)) (at? s (fx+ i 4) end #\-)
       (fx= (digits s (fx+ i 5) (fx+ i 7)) (fx+ i 7)) (at? s (fx+ i 7) end #\-)
       (fx= (digits s (fx+ i 8) (fx+ i 10)) (fx+ i 10))))

(define (time-at s i end)
  (let ([j (digits s i (fxmin end (fx+ i 2)))])
    (and (fx> j i) (at? s j end #\:) (fx<= (fx+ j 3) end)
         (fx= (digits s (fx+ j 1) (fx+ j 3)) (fx+ j 3))
         (make-range 'time i (fx+ j 3)))))

(define (interval-end s i end)
  (let ([j (digits s i end)])
    (and (fx> j i) (fx< j end) (memv (string-ref s j) '(#\h #\d #\w #\m #\y)) (fx+ j 1))))

(define (modifier s i end)
  (let* ([delay? (at? s i end #\-)]
         [start (cond [(or (prefix? s i end "++") (prefix? s i end ".+") (prefix? s i end "--")) (fx+ i 2)]
                      [(or delay? (at? s i end #\+)) (fx+ i 1)] [else #f])]
         [j (and start (interval-end s start end))])
    (and j (make-range (if delay? 'delay 'repeater) i
             (or (and (at? s j end #\/) (interval-end s (fx+ j 1) end)) j)))))

(define (range-finish s start end)
  ;; The first time needs a word boundary; the second needs a preceding
  ;; time and hyphen, even in an unfinished word like Tue12:30-13:00.
  (let loop ([i (fx+ start 4)])
    (and (fx< i end)
         (or (and (at? s i end #\-) (at? s (fx- i 3) end #\:)
                  (digit? (string-ref s (fx- i 4)))
                  (digit? (string-ref s (fx- i 2))) (digit? (string-ref s (fx- i 1)))
                  (time-at s (fx+ i 1) end))
             (loop (fx+ i 1))))))

(define (date-parts s a b diary?)
  (let ([z (if diary?
               (let ([close (matching-close s (fx+ a 2) b #\( #\))]) (if close (fx+ close 1) b))
               (fx+ a 10))])
    (let loop ([i z] [parts (list (make-range (if diary? 'diary 'date) a z))] [timed? #f] [range? #f])
      (if (fx>= i b) (reverse parts)
          (let* ([start (blanks s i b)] [end (word-end s start b)]
                 [time (and (not timed?) (time-at s start end))]
                 [finish (and (not range?) (range-finish s start end))]
                 [part (or time (modifier s start end))]
                 [parts (if part (cons part parts) parts)])
            (loop end (if finish (cons finish parts) parts) (or timed? time finish) (or range? finish)))))))

(define (stamp-close s i end)
  (and (fx< i end)
       (case (string-ref s i)
         [(#\> #\]) i]
         [(#\< #\[ #\return #\newline) #f]
         [else (stamp-close s (fx+ i 1) end)])))

(define (timestamp s i end)
  (define (number i n) (string->number (substring s i (fx+ i n))))
  (let* ([a (fx+ i 1)] [active? (at? s i end #\<)]
         [diary? (and active? (prefix? s a end "%%("))]
         [b (and (or diary? (date-at? s a end)) (stamp-close s a end))])
    (and b
         (let* ([parts (date-parts s a b diary?)]
                [times (filter (lambda (p) (eq? (range-kind p) 'time)) parts)]
                [time (and (pair? times)
                           (not (at? s (fx- (range-start (car times)) 1) b #\-)) (car times))]
                [hour (and time (range-start time))] [minute (and time (fx- (range-end time) 2))]
                [next (fx+ b 4)]
                [close (and (not diary?) (or (prefix? s (fx+ b 1) end "--<") (prefix? s (fx+ b 1) end "--["))
                            (date-at? s next end) (stamp-close s next end))]
                [range? (or close (and (pair? times) (or (not time) (pair? (cdr times)))))]
                [type (cond [diary? 'diary] [active? (if range? 'active-range 'active)]
                            [else (if range? 'inactive-range 'inactive)])]
                [last (or close b)])
           (node 'timestamp i (fx+ last 1) '()
             (list (make-range 'open i a) (and close (make-range 'separator b next))
                   (make-range 'close last (fx+ last 1)))
             (if close (append parts (date-parts s next close #f)) parts)
             (list (cons 'type type) (cons 'year (and (not diary?) (number a 4)))
                   (cons 'month (and (not diary?) (number (fx+ a 5) 2)))
                   (cons 'day (and (not diary?) (number (fx+ a 8) 2)))
                   (cons 'hour (and time (number hour (fx- minute hour 1))))
                   (cons 'minute (and time (number minute 2)))))))))

(define (planning-line s kind start a b end)
  (let loop ([i a] [parts '()] [dates '()] [marks '()] [effective '()])
    (cond
      [(fx>= i b) (node kind start end (reverse dates) (reverse marks) (reverse parts) effective)]
      [(prefix? s i b "=>")
       (loop b (cons (between 'duration (blanks s (fx+ i 2) b) (trim s (fx+ i 2) b)) parts)
         dates (cons (make-range 'separator i (fx+ i 2)) marks) effective)]
      [else
       (let* ([colon (skip s i b letter?)]
              [key (and (at? s colon b #\:)
                        (if (eq? kind 'clock) 'clock
                            (case (substring s i colon)
                              [("DEADLINE") 'deadline] [("SCHEDULED") 'scheduled]
                              [("CLOSED") 'closed] [else #f])))]
              [j (if key (fx+ colon 1) (word-end s i b))]
              [part (and key (make-range key i j))]
              [next (blanks s j b)]
              [date (and key (fx< next b) (memv (string-ref s next) '(#\< #\[)) (timestamp s next b))])
         (loop (if date (blanks s (range-end date) b) next) (cons part parts)
           (if date (cons date dates) dates) (cons part marks)
           (if date (cons (cons key date) effective) effective)))])))

(define (clock? s start end)
  (define (duration? a)
    (let* ([i (blanks s (fx+ a 2) end)] [j (digits s i end)])
      (and (prefix? s a end "=>") (fx> j i) (at? s j end #\:)
           (fx= (fx+ j 3) end) (fx= (digits s (fx+ j 1) end) end))))
  (define (date-end i)
    (and (at? s i end #\[) (date-at? s (fx+ i 1) end) (find-char s (fx+ i 11) end #\])))
  (or (duration? start)
      (let ([j (date-end start)])
        (and j (or (fx= (fx+ j 1) end)
                   (and (prefix? s (fx+ j 1) end "--[")
                        (let ([k (date-end (fx+ j 3))])
                          (and k (duration? (blanks s (fx+ k 1) end))))))))))
