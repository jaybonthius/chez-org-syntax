# chez-org-syntax

An Org parser for threaded Chez Scheme 10.4.1. It reads a string without following links, loading other files or running code.

```scheme
(import (chezscheme) (org-syntax))
(define text "* TODO Read [[file:notes.org][notes]]\n")
(define tree (org-parse text))
(define heading (vector-ref (org-children tree) 0))
(define title (org-part heading 'title))
(substring text (org-start title) (org-end title)) ; "Read [[file:notes.org][notes]]"
```

`org-parse` takes two optional lists of strings: default TODO words and extra link types. The defaults are `("TODO" "DONE")` and `()`. A `"|"` separates unfinished and finished words; without it the last word is finished. File keywords take precedence.

`org-kind`, `org-start` and `org-end` apply to nodes and named ranges. Offsets count characters in the original string from zero, exclude the end and count both characters of CRLF. Headlines cover whole subtrees. Headlines and sections include trailing blank lines; other elements stop after their last nonblank line. `org-children`, `org-markup`, `org-contents` and `org-parts` return immutable vectors. Markup and contents partition the node; plain text lies between children. `org-path-at` takes a node and offset and returns the enclosing nodes, innermost first.

`org-part` finds a source range by name, `org-property` a computed value. Both return `#f` for absence. For example, a `headline` has a `title` part and a `level` property. A `link` has an `address`, an optional `description` and properties `format`, `type` and `path`. See `tests/parts-test.sps` for more examples.

`make deps test` uses [chez-test](https://github.com/jaybonthius/chez-test) in `../chez-test`. `make differential ORG_LISP=/path/to/org/lisp` compares against byte-compiled Org 9.8.7 using Emacs and Python 3.10 or later. It fetches the pinned public documents in `tests/corpus.txt` into a temporary directory unless you supply `CORPUS='a.org b.org'`. `make bench` accepts the same file list. Set `SCHEME` to the Chez executable and `LEVEL` to 2 (default) or 3.
