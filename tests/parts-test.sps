(import (chezscheme) (test) (org-syntax))

(define (first node kind)
  (or (and (eq? kind (org-kind node)) node)
      (exists (lambda (child) (first child kind)) (vector->list (org-children node)))))

(define (extract s r) (and r (substring s (org-start r) (org-end r))))
(define (parts s n names) (map (lambda (k) (extract s (org-part n k))) names))
(define (marks s n) (map (lambda (r) (extract s r)) (vector->list (org-markup n))))

(test "empty document and invalid arguments"
  (let ([tree (org-parse "")])
    (check (org-node? tree))
    (check-equal? '#() (org-path-at tree 0))
    (check-equal? '#() (org-children tree))
    (check-equal? '#() (org-contents tree))
    (check-raises assertion-violation? (org-parse #f))
    (check-raises assertion-violation? (org-parse "" '(TODO DONE)))
    (check-raises assertion-violation? (org-parse "" '() '("")))
    (check-raises assertion-violation? (org-path-at tree -1))
    (check-raises assertion-violation? (org-path-at #f 0))
    (check-raises assertion-violation? (org-start 0))
    (check-raises assertion-violation? (org-kind 'headline))
    (check-raises assertion-violation? (org-end '()))
    (check-raises assertion-violation? (org-property tree "level"))
    (check-raises assertion-violation? (org-part tree #f))
    (check-raises assertion-violation? (org-children 0))
    (check-raises assertion-violation? (org-markup 0))
    (check-raises assertion-violation? (org-parts 0))
    (check-raises assertion-violation? (org-contents 0))))

(test "offsets count original characters and exclude the end"
  (let* ([s "* 🦑\r\n- [[#a][*b*]]"] [tree (org-parse s)] [bold (first tree 'bold)])
    (check-equal? 5 (org-start (first tree 'plain-list)))
    (check-equal? (string-length s) (org-end tree))
    (check-equal? '(bold link paragraph item plain-list section headline org-data)
      (map org-kind (vector->list (org-path-at tree (org-start bold)))))
    (check-equal? 'link (org-kind (vector-ref (org-path-at tree (org-end bold)) 0)))
    (check-equal? '#() (org-path-at tree (string-length s)))
    (check-equal? '("*" "*") (marks s bold))
    (check-equal? '("[[" "][" "]]") (marks s (first tree 'link)))))

(test "file sequences replace caller words; custom link types extend the defaults"
  (let* ([s "* NEXT x\n* WAIT y\n[[denote:id]] https://x\n"]
         [options '("WAIT" "|" "STOP" "SENT")]
         [tree (org-parse s options '("denote"))]
         [file (org-parse (string-append s "#+TODO: NEXT(n) | SENT\n#+TYP_TODO: OPEN CLOSED") options '("denote"))])
    (check-equal? '#("WAIT" "STOP" "SENT") (org-property tree 'todo-words))
    (check-equal? '#("STOP" "SENT") (org-property tree 'done-words))
    (check-equal? '#("NEXT" "SENT" "OPEN" "CLOSED") (org-property file 'todo-words))
    (check-equal? '#("SENT" "CLOSED") (org-property file 'done-words))
    (check (immutable-vector? (org-property file 'todo-words)))
    (check (immutable-string? (vector-ref (org-property file 'todo-words) 0)))
    (check-equal? #f (org-property (first tree 'headline) 'todo-type))
    (check-equal? 'todo (org-property (first file 'headline) 'todo-type))
    (check-equal? "denote" (org-property (first file 'link) 'type))
    (check-equal? "fuzzy" (org-property (first (org-parse s) 'link) 'type))
    (check-equal? #f (org-part (vector-ref (org-children file) 1) 'todo))))

(test "headings with late priority, planning, properties and ranges of dates"
  (let* ([s (string-append "** DONE not title [#B] COMMENT rest :a:b:\n"
              "CLOSED: [2024-03-04 Mon 9:30] SCHEDULED: <2024-03-05 Tue 13:00-14:15 ++2w --1d>\n"
              ":PROPERTIES:\n:ID: a1\n:END:\n")]
         [tree (org-parse s)] [h (first tree 'headline)] [plan (first h 'planning)]
         [date (vector-ref (org-children plan) 1)] [drawer (first h 'property-drawer)])
    (check-equal? '("**" "DONE" "[#B]" "COMMENT" "rest" ":a:b:" "a")
      (parts s h '(stars todo priority comment title tags tag)))
    (check-equal? '("CLOSED:" "SCHEDULED:") (parts s plan '(closed scheduled)))
    (check-equal? '("2024-03-05" "13:00" "++2w" "--1d") (parts s date '(date time repeater delay)))
    (check-equal? 'active-range (org-property date 'type))
    (check-equal? '(":PROPERTIES:\n" ":END:") (marks s drawer))
    (check-equal? '("ID" "a1") (parts s (first drawer 'node-property) '(key value)))))

(test "an item's own punctuation, tag and body"
  (let* ([s "- [@3] [-] prev :: *term* :: description\n  - [X] child\n"]
         [item (first (org-parse s) 'item)])
    (check-equal? '("-" "[@3]" "[-]" "prev :: *term*" "description\n  - [X] child\n")
      (parts s item '(bullet counter checkbox tag body)))
    (check-equal? '("-" "[@3]" "[-]" "::") (marks s item))
    (check-equal? 'trans (org-property item 'checkbox))))

(test "affiliations and blocks retain their own markup"
  (let* ([s "#+caption[short]: a *caption*\n#+begin_src sh -n 2 :x arg\n,* hi\n#+end_src\n"]
         [block (first (org-parse s) 'src-block)] [caption (first block 'keyword)])
    (check (org-property caption 'affiliated?))
    (check-equal? '("caption" "short" "a *caption*") (parts s caption '(key option value)))
    (check-equal? '("sh" "-n 2" ":x arg" ",* hi\n") (parts s block '(language switches parameters body)))
    (check-equal? '("#+begin_src sh -n 2 :x arg\n" "#+end_src") (marks s block))
    (check-equal? "*caption*" (extract s (first caption 'bold)))))

(test "table separators and formula"
  (let* ([s "| a | =x|y= |\n#+TBLFM: $1=$2\n"] [table (first (org-parse s) 'table)])
    (check-equal? '("|" "|" "|" "|") (marks s (first table 'table-row)))
    (check-equal? '("$1=$2") (parts s table '(formula)))
    (check-equal? #f (first table 'verbatim))))

(test "abbreviations and radio targets work above their declarations"
  (let* ([s (string-copy "[[doc::word][title]] RED    fish\n#+LINK: doc https://site/%s\n<<<red fish>>>\n")]
         [tree (org-parse s)] [links (org-children (first tree 'paragraph))] [first-link (vector-ref links 0)])
    (check-equal? '("doc::word" "title") (parts s first-link '(address description)))
    (check-equal? "radio" (org-property (vector-ref links 1) 'type))
    (string-fill! s #\!)
    (check-equal? "//site/word" (org-property first-link 'path))
    (check (immutable-string? (org-property first-link 'path)))))

(test "a bare carriage return within a planning line is data"
  (let ([s "* h\nSCHEDULED: a\rb"]) (check-equal? (string-length s) (org-end (org-parse s)))))

(test "planning distinguishes dates from text after a lower-case keyword"
  (let* ([s "* h\nscheduled: <2024-01-01> DEADLINE:<2024-01-02>\n"]
         [plan (first (org-parse s) 'planning)])
    (check-equal? '(#f "DEADLINE:") (parts s plan '(scheduled deadline)))
    (check-equal? 1 (vector-length (org-children plan)))
    (check-equal? '("2024-01-02") (parts s (first plan 'timestamp) '(date)))))
