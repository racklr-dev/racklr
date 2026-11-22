#lang racket

;; tools/js-ts-unknown-census.rkt <dir> [<dir> ...]
;;
;; The TS/JS analog of the unknown-census summary: scan + infer with the
;; javascript-lexicon and report how many functions / files still carry an
;; `unknown` leaf. This is the zero-unknown aiming instrument for JS/TS
;; corpora, not the full lever-attributed census.

(require racklr/uir
         racklr/effects/contract
         "js-ts-fx-rows.rkt")

(define (main)
  (define dirs (filter (λ (a) (not (string-prefix? a "--")))
                       (vector->list (current-command-line-arguments))))
  (unless (pair? dirs)
    (eprintf "usage: js-ts-unknown-census.rkt <dir> ...\n")
    (exit 2))
  (define-values (rows failed) (js-ts-corpus-rows dirs))
  (define unknown-fns 0)
  (define unknown-files (set))
  (for ([(k row) (in-hash rows)])
    (when (for/or ([e (in-list (uir-effect-row-entries row))])
            (eq? (effect-name-symbol e) 'unknown))
      (set! unknown-fns (add1 unknown-fns))
      (set! unknown-files (set-add unknown-files (car k)))))
  (printf "files scanned: ~a\n" (+ (hash-count rows) (length failed)))
  (printf "unknown functions: ~a\n" unknown-fns)
  (printf "unknown files: ~a\n" (set-count unknown-files)))

(module+ main (main))
