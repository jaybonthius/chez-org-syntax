(import (chezscheme) (test) (org-syntax))
(include "ranges.ss")

(define fragments
  '#("a" "\x0;" "\x200b;" "\t" "\n" "\r" "\r\n" " " "_" "#" "#+" "-" "+" "*" "$" "$$" "\\" "\\_ "
     ":" "::" "@" "@@a:" "[[" "]]" "[fn:" "[cite:" "<<<" ">>>" "[" "]" "{" "}" "(" ")" "|" "\n| " "||" "\n* "
     "\n#+begin_src " "\n#+begin_quote\n" "\n#+end_src\n" "\n#+end_quote\n" "\n#+name: a\n" "\n#+caption: "
     "\n:properties:\n" "\n:end:\n" ":x:" "\n- " "\n  - " "[X]" "[1/3]" "[@b]" "1. " "src_l{" "call_f(" "_*"
     "#+TODO: " "\nSCHEDULED: " "<2025-12-31" "CLOCK: " "<http:" "http:" "#+BEGIN:" "#+END:" "\\begin{a}" "\\end{a}"
     "🦑" "[2021-01-01]" "~" "=" "<<<A>>>" "{{{" "{{{m(" "}}}" "TODO" "[#1]" "/"))

(random-seed 7654321)
(test "ranges on generated documents"
  (do ([k 0 (+ k 1)]) ((= k 10000))
    (let ([s (call-with-string-output-port
               (lambda (out)
                 (do ([n (random 80) (- n 1)]) ((= n 0))
                   (put-string out (vector-ref fragments (random (vector-length fragments)))))))])
      (check-ranges s (org-parse s)))))

(test "nested emphasis"
  (let* ([s (string-append (make-string 10000 #\*) "a" (make-string 10000 #\*))]
         [tree (org-parse s)])
    (check-ranges s tree)
    (check-equal? 10003 (vector-length (org-path-at tree 10000)))))
