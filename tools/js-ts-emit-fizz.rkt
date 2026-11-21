#lang racket

;; tools/js-ts-emit-fizz.rkt <dir> [<dir> ...]
;;
;; The TS/JS analog of emit-fizz.rkt: infer effect rows with the
;; javascript-lexicon and synthesize a .fizz contract (one capability per
;; effect domain the corpus uses, one component per module with a `needs` row).

(require racket/list
         racket/path
         racket/string
         racklr/uir
         racklr/effects/contract
         "js-ts-fx-rows.rkt")

(define (domain-cap-name d) (string-titlecase (symbol->string d)))

(define (sanitize-id s)
  (define cleaned (regexp-replace* #rx"[^a-zA-Z0-9_]" s "_"))
  (if (regexp-match? #rx"^[0-9]" cleaned)
      (string-append "_" cleaned)
      cleaned))

(define (emit-fizz system-name domains comp-domains)
  (define caps
    (string-join
     (for/list ([d (in-list (sort (set->list domains) symbol<?))])
       (format "  capability ~a { op() -> Unit }\n" (domain-cap-name d)))
     ""))
  (define comps
    (string-join
     (for/list ([comp (in-list (sort (hash-keys comp-domains) string<?))])
       (define ds (sort (set->list (hash-ref comp-domains comp)) symbol<?))
       (define needs (string-join (map domain-cap-name ds) ", "))
       (if (string=? needs "")
           (format "  component ~a {}\n" (sanitize-id comp))
           (format "  component ~a needs ~a {}\n" (sanitize-id comp) needs)))
     ""))
  (format "system ~a {\n~a~a}\n" system-name caps comps))

(define (main)
  (define dirs (filter (λ (a) (not (string-prefix? a "--")))
                       (vector->list (current-command-line-arguments))))
  (unless (pair? dirs)
    (eprintf "usage: js-ts-emit-fizz.rkt <dir> ...\n")
    (exit 2))
  (define-values (rows failed) (js-ts-corpus-rows dirs))
  (define comp-domains (make-hash))
  (for ([(k row) (in-hash rows)])
    (define comp (car k))
    (define doms (hash-ref! comp-domains comp set))
    (for ([e (in-list (uir-effect-row-entries row))])
      (define d (effect-name-symbol e))
      (unless (memq d '(unknown dynamic pure))
        (hash-set! comp-domains comp (set-add doms d)))))
  (define all-domains
    (for/fold ([s (set)]) ([(comp ds) (in-hash comp-domains)])
      (set-union s ds)))
  (define system-name
    (string-titlecase
     (let ([b (path->string (file-name-from-path
                              (simplify-path (path->complete-path (first dirs)))))])
       (if (equal? b "") "System" b))))
  (display (emit-fizz system-name all-domains comp-domains)))

(module+ main (main))
