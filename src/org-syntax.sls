(library (org-syntax)
  (export org-parse org-path-at

          org-node? org-kind org-start org-end org-children
          org-markup org-contents org-parts org-part org-property)
  (import (chezscheme))

  (include "org-syntax/tree.ss")
  (include "org-syntax/text.ss")
  (include "org-syntax/lines.ss")
  (include "org-syntax/settings.ss")
  (include "org-syntax/entities.ss")
  (include "org-syntax/timestamps.ss")
  (include "org-syntax/links.ss")
  (include "org-syntax/literals.ss")
  (include "org-syntax/objects.ss")
  (include "org-syntax/parts.ss")
  (include "org-syntax/heading.ss")
  (include "org-syntax/elements.ss")

  (define org-parse
    (case-lambda
      [(text) (org-parse text '("TODO" "DONE"))]
      [(text todo-words) (org-parse text todo-words '())]
      [(text todo-words link-types)
       (define (words? value)
         (and (list? value) (for-all (lambda (s) (and (string? s) (not (string=? s "")))) value)))
       (unless (string? text) (assertion-violation 'org-parse "expected a string" text))
       (unless (words? todo-words) (assertion-violation 'org-parse "invalid TODO words" todo-words))
       (unless (words? link-types) (assertion-violation 'org-parse "invalid link types" link-types))
       (parse-document text todo-words link-types)])))
