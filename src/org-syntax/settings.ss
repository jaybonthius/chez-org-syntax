(define-record-type settings
  (sealed #t)
  (fields todo-words done-words states types max-type-length abbreviations radio))

(define link-types
  '("id" "file+sys" "file+emacs" "shell" "news" "mailto" "https" "http" "ftp"
    "shortdoc" "help" "file" "elisp" "doi" "w3m" "bbdb" "bibtex" "docview" "gnus"
    "info" "irc" "mhe" "rmail" "eww"))

(define (file-settings s lines defaults extra-types)
  (define states (string-table))
  (define types (string-table))
  (define abbreviations (string-table))
  (define max-type-length 0)
  (define all '())
  (define done '())
  (define (sequence! xs)
    (let loop ([xs xs] [finished? #f])
      (unless (null? xs)
        (let* ([x (car xs)] [end (string-length x)] [suffix (find-char x 0 end #\()]
               [name (string->immutable-string (if suffix (substring x 0 suffix) x))])
          (cond [(string=? x "|") (loop (cdr xs) #t)]
                [else
                 (let ([done? (or finished? (null? (cdr xs)))])
                   (unless (string=? name "")
                     (set! all (cons name all))
                     (when done? (set! done (cons name done)))
                     (hashtable-set! states name (if done? 'done 'todo))))
                 (loop (cdr xs) finished?)])))))
  (for-each (lambda (type)
              (set! max-type-length (fxmax max-type-length (string-length type)))
              (hashtable-set! types (string-downcase type) #t))
    (append extra-types link-types))
  (let loop ([i 0])
    (when (fx< i (vector-length lines))
      (let* ([l (vector-ref lines i)] [data (line-data l)] [end (line-end l)])
        (case (line-kind l)
          [(keyword)
           (let ([a (keyword-value data)])
             (case (keyword-name data)
               [("TODO" "SEQ_TODO" "TYP_TODO") (sequence! (words s a end))]
               [("LINK") (let* ([b (word-end s a end)] [c (blanks s b end)])
                           (when (fx< c end)
                             (hashtable-set! abbreviations (substring s a b) (substring s c (trim s c end)))))]))
           (loop (fx+ i 1))]
          [(block)
           (if (and (line-close l) (member data '("src" "example" "comment" "export" "verse")))
               (loop (fx+ (line-close l) 1)) (loop (fx+ i 1)))]
          [(latex-environment) (loop (fx+ (or (line-close l) i) 1))]
          [else (loop (fx+ i 1))]))))
  (when (null? all) (sequence! defaults))
  (make-settings (freeze (reverse all)) (freeze (reverse done)) states (hashtable-copy types #f) max-type-length abbreviations #f))
