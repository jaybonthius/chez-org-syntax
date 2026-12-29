(define-record-type settings
  (sealed #t)
  (fields todo-words done-words states types suffixes abbreviations radio))

(define link-types
  '("id" "file+sys" "file+emacs" "shell" "news" "mailto" "https" "http" "ftp"
    "shortdoc" "help" "file" "elisp" "doi" "w3m" "bbdb" "bibtex" "docview" "gnus"
    "info" "irc" "mhe" "rmail" "eww"))

(define-record-type type-branch
  (sealed #t)
  (fields (mutable terminal?) edges))

;; A single colon can have a candidate before every hyphen. Testing those
;; starts separately would lowercase and copy a quadratic number of characters.
(define (type-index names)
  (let ([root (make-type-branch #f (make-eqv-hashtable 1))])
    (for-each
      (lambda (name)
        (let loop ([i (fx- (string-length name) 1)] [branch root])
          (if (fx< i 0)
              (type-branch-terminal?-set! branch #t)
              (let* ([c (char-downcase (string-ref name i))]
                     [edges (type-branch-edges branch)]
                     [child (or (hashtable-ref edges c #f)
                                (let ([child (make-type-branch #f (make-eqv-hashtable 1))])
                                  (hashtable-set! edges c child) child))])
                (loop (fx- i 1) child))))) names)
    root))

(define default-type-index (type-index link-types))

(define (file-settings s declarations defaults extra-types)
  (define states (string-table))
  (define types (string-table))
  (define abbreviations (string-table))
  (define all '())
  (define done '())
  ;; At optimize-level 2, for-all measures the whole list before it looks at
  ;; the first element, which is quadratic when asked at every word.
  (define (only-bars? xs)
    (or (null? xs) (and (string=? (car xs) "|") (only-bars? (cdr xs)))))
  (define (sequence! xs)
    (let loop ([xs xs] [finished? #f])
      (unless (null? xs)
        (let* ([x (car xs)] [end (string-length x)]
               [suffix (and (fx> end 0) (char=? (string-ref x (fx- end 1)) #\))
                            (find-char x 0 end #\())]
               [name (string->immutable-string (if suffix (substring x 0 suffix) x))])
          (cond [(string=? x "|") (loop (cdr xs) #t)]
                [else
                 (let ([done? (or finished? (only-bars? (cdr xs)))])
                   (unless (string=? name "")
                     (set! all (cons name all))
                     (when done? (set! done (cons name done)))
                     (hashtable-set! states name (if done? 'done 'todo))))
                 (loop (cdr xs) finished?)])))))
  (for-each (lambda (type)
              (hashtable-set! types (string-downcase type) #t))
    (append extra-types link-types))
  (for-each
    (lambda (line)
      (let* ([data (line-data line)] [a (keyword-value data)] [end (line-end line)])
        (case (keyword-name data)
          [("TODO" "SEQ_TODO" "TYP_TODO") (sequence! (words s a end))]
          [("LINK") (let* ([b (word-end s a end)] [c (blanks s b end)])
                      (when (fx< c end)
                        (hashtable-set! abbreviations (substring s a b) (substring s c (trim s c end)))))])))
    declarations)
  (when (null? all) (sequence! defaults))
  (make-settings (freeze (reverse all)) (freeze (reverse done)) states (hashtable-copy types #f)
    (if (null? extra-types) default-type-index (type-index (append extra-types link-types))) abbreviations #f))
