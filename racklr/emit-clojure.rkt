#lang racket

;; Clojure UIR → text emitter (Phase 7). Inverse of lower-clojure.rkt, and the
;; Jolt back end for the racklr→jolt conversion: any node a front end lowers —
;; Racket modules/structs, Python classes/try/with, JS — renders as Clojure
;; source with no `?tag` fallback. Canonical reader-macro calls are re-sugared:
;; quote → ', deref → @, with-meta → ^, vector → [...], hash-set → #{...},
;; fn* → #(...).

(require racklr/uir
         racklr/emit-contract
         racklr/emit-effects
         racklr/effects/infer)

(provide emit-clojure)

;; ── Effect-row rendering (Clojure keyword-keyed map) ────────────────
;;
;; The row's spelling is owned by the emit contract (racklr/emit-effects): a
;; keyword-keyed map placed in the `defn` attr-map, where the reader keeps it on
;; the var (the outer-`^` shape is dropped by the reader).

;; ── Top level ────────────────────────────────────────────────────────

;; Implements the emit contract (racklr/emit-contract): UIR plus an optional
;; explicit effect row in, Clojure source out. Clojure's native row vocabulary
;; is the `:__effects__` metadata map on the entry defn, which is where the
;; reader and Jolt actually keep it.
;;
;; Inference also attaches rows to named functions before emission
;; (`#:wrap-anonymous? #f`: Clojure has its own row placement, so the JS/Python
;; guard wrapper convention does not apply).
(define (emit-clojure uir [row #f])
  (define sourced (attach-root-row 'emit-clojure uir row))
  (define annotated (annotate-effects sourced #:wrap-anonymous? #f))
  (cond
    [(uir-module? annotated) (emit-module annotated)]
    [(uir-block? annotated)
     (string-join (map emit-form (uir-block-stmts annotated)) "\n")]
    [else (emit-form annotated)]))

;; ── Module / import / export ─────────────────────────────────────────

;; (ns name (:require [src] ...)) plus the body. A Racket module's `provide`
;; has no Clojure spelling (Jolt namespaces are open), so exports are kept as a
;; comment; the body's own import/export declaration stmts are already
;; represented in the ns form and are skipped there.
(define (emit-module uir)
  (define name (uir-module-name uir))
  (define imports (uir-module-imports uir))
  (define exports (uir-module-exports uir))
  (define body (uir-module-body uir))
  (define ns-name (if (uir-symbol? name) (uir-symbol-name name) (emit-form name)))
  (define require-clauses
    (filter values (map emit-import-clause imports)))
  (define ns-form
    (if (null? require-clauses)
        (format "(ns ~a)" ns-name)
        (format "(ns ~a\n  (:require\n    ~a))"
                ns-name
                (string-join require-clauses "\n    "))))
  (define export-comment
    (if (null? exports)
        ""
        (string-append "\n; export: "
                       (string-join (map (λ (e) (emit-export-names e)) exports) " "))))
  (define stmts
    (filter (λ (s) (not (or (uir-import? s) (uir-export? s))))
            (if (uir-block? body) (uir-block-stmts body) (list body))))
  (define body-str (string-join (map emit-form stmts) "\n"))
  (string-append ns-form export-comment
                 (if (string=? body-str "") "" (string-append "\n" body-str))))

;; The :require libspec for one uir-import: `[source]` or `[source :refer [names]]`.
(define (emit-import-clause uir)
  (define src (import-source-string uir))
  (define names (uir-import-names uir))
  (if (or (not src) (equal? src "require") (equal? src "external"))
      #f
      (if (null? names)
          (format "[~a]" src)
          (format "[~a :refer [~a]]" src (string-join (map uir-symbol-name names) " ")))))

(define (import-source-string uir)
  (define src (uir-import-source uir))
  (cond [(uir-string? src) (uir-string-value src)]
        [(uir-symbol? src) (uir-symbol-name src)]
        [else (emit-form src)]))

(define (emit-export-names uir)
  (string-join (map (λ (n) (if (uir-symbol? n) (uir-symbol-name n) (emit-form n)))
                    (uir-export-names uir))
               " "))

;; ── Forms ────────────────────────────────────────────────────────────

(define (emit-form uir)
  (cond
    [(uir-null? uir) "nil"]
    [(uir-bool? uir) (if (uir-bool-value uir) "true" "false")]
    [(uir-number? uir) (uir-number-value uir)]
    [(uir-string? uir) (string-append "\"" (escape-clj-string (uir-string-value uir)) "\"")]
    [(uir-fstring? uir) (string-append "\"" (escape-clj-string (uir-fstring-value uir)) "\"")]
    [(uir-symbol? uir) (uir-symbol-name uir)]
    [(uir-var? uir) (uir-symbol-name (uir-var-name uir))]
    [(uir-list? uir) (string-append "(" (string-join (map emit-form (uir-list-items uir)) " ") ")")]
    [(uir-record? uir)
     (string-append "{"
                    (string-join
                     (map (λ (e) (string-append (emit-form (car e)) " " (emit-form (cdr e))))
                          (uir-record-entries uir))
                     " ")
                    "}")]
    [(uir-call? uir) (emit-call uir)]
    [(uir-fn? uir) (emit-fn uir)]
    [(uir-let? uir)
     (string-append "(let [" (emit-form (uir-let-name uir)) " "
                    (emit-form (uir-let-value uir)) "] "
                    (emit-form (uir-let-body uir)) ")")]
    [(uir-if? uir)
     (string-append "(if " (emit-form (uir-if-test uir)) " "
                    (emit-form (uir-if-then uir)) " "
                    (emit-form (uir-if-else uir)) ")")]
    [(uir-block? uir)
     (string-append "(do " (string-join (map emit-form (uir-block-stmts uir)) " ") ")")]
    [(uir-return? uir) (emit-form (uir-return-value uir))]
    [(uir-set!? uir)
     (string-append "(def " (emit-form (uir-set!-name uir)) " "
                    (emit-form (uir-set!-value uir)) ")")]
    [(uir-ann-set!? uir)
     (string-append "(def " (emit-form (uir-ann-set!-lhs uir)) " "
                    (emit-form (uir-ann-set!-value uir)) ")")]
    [(uir-walrus? uir)
     (string-append "(let [" (emit-form (uir-walrus-name uir)) " "
                    (emit-form (uir-walrus-value uir)) "] "
                    (emit-form (uir-walrus-name uir)) ")")]
    [(uir-module? uir) (emit-module uir)]
    [(uir-import? uir)
     (string-append "(require '" (import-source-string uir) ")")]
    [(uir-export? uir)
     (string-append "; export: " (emit-export-names uir))]
    [(uir-class? uir) (emit-class uir)]
    [(uir-field? uir) (emit-form (uir-field-name uir))]
    [(uir-method? uir) (emit-method uir)]
    [(uir-get? uir) (emit-get uir)]
    [(uir-for-each? uir) (emit-for-each uir)]
    [(uir-while? uir) (emit-while uir)]
    [(uir-try? uir) (emit-try uir)]
    [(uir-with? uir) (emit-with uir)]
    [(uir-await? uir) (string-append "(await " (emit-form (uir-await-expr uir)) ")")]
    [(uir-yield? uir)
     (string-append "(yield " (emit-form (uir-yield-value uir)) ")")]
    [(uir-decorated? uir) (emit-form (uir-decorated-inner uir))]
    [(uir-paren? uir) (emit-form (uir-paren-inner uir))]
    [(uir-typed-param? uir) (emit-form (uir-typed-param-name uir))]
    [(uir-type-alias? uir)
     (string-append "(def " (emit-form (uir-type-alias-name uir)) " "
                    (emit-form (uir-type-alias-value uir)) ")")]
    [(uir-new? uir) (emit-new uir)]
    [(uir-index? uir)
     (string-append "(nth " (emit-form (uir-index-base uir)) " "
                    (emit-form (uir-index-index uir)) ")")]
    [(uir-spread? uir) (emit-form (uir-spread-expr uir))]
    [(uir-char? uir) (uir-char-value uir)]
    [(uir-named-arg? uir)
     (string-append ":" (emit-form (uir-named-arg-name uir)) " "
                    (emit-form (uir-named-arg-value uir)))]
    [(uir-ascribe? uir) (emit-form (uir-ascribe-expr uir))]
    [(uir-implicit-ref? uir) (emit-form (uir-implicit-ref-name uir))]
    [(uir-type-params? uir)
     (string-join (map emit-form (uir-type-params-params uir)) " ")]
    [(uir-import-alias? uir)
     (string-append "(require '[" (emit-form (uir-import-alias-source uir))
                    " :as " (emit-form (uir-import-alias-alias uir)) "])")]
    [(uir-enum? uir) (emit-enum uir)]
    [(uir-enum-variant? uir) (emit-form (uir-enum-variant-name uir))]
    [(uir-struct? uir) (emit-struct uir)]
    [(uir-match? uir) (emit-match uir)]
    [(uir-case? uir) (emit-case uir)]
    [(or (uir-pat-literal? uir) (uir-pat-capture? uir) (uir-pat-wildcard? uir)
         (uir-pat-value? uir) (uir-pat-or? uir) (uir-pat-as? uir)
         (uir-pat-sequence? uir) (uir-pat-star? uir) (uir-pat-mapping? uir)
         (uir-pat-double-star? uir) (uir-pat-class? uir) (uir-pat-group? uir))
     (emit-pattern uir)]
    [else (format "?~a" (uir-tag uir))]))

(define (escape-clj-string s)
  ;; Re-escape backslashes and double quotes for a Clojure string literal.
  (list->string
   (append-map (λ (ch)
                 (case ch
                   [(#\\) (list #\\ #\\)]
                   [(#\") (list #\\ #\")]
                   [(#\newline) (list #\\ #\n)]
                   [(#\return) (list #\\ #\r)]
                   [(#\tab) (list #\\ #\t)]
                   [else (list ch)]))
               (string->list s))))

;; Is `s` a valid Clojure symbol name usable after `.-` / `.`?
(define (clj-symbol-name? s)
  (and (string? s) (positive? (string-length s))
       (regexp-match? #rx"^[-A-Za-z*+!?_<>=][-A-Za-z0-9*+!?_<>=/.]*$" s)))

;; ── Calls (re-sugar canonical reader macros) ─────────────────────────

(define (emit-call uir)
  (define callee (uir-call-callee uir))
  (define args (uir-call-args uir))
  ;; Method call: (mcall base "method" args) → (.method base args...).
  (cond
    [(and (uir-get? callee)
          (uir-string? (uir-get-field callee))
          (clj-symbol-name? (uir-string-value (uir-get-field callee))))
     (string-append "(." (uir-string-value (uir-get-field callee)) " "
                    (emit-form (uir-get-base callee))
                    (if (null? args) "" (string-append " " (string-join (map emit-form args) " ")))
                    ")")]
    [else
     (define name (and (uir-symbol? callee) (uir-symbol-name callee)))
     (cond
       [(and name (equal? name "vector")) (string-append "[" (string-join (map emit-form args) " ") "]")]
       [(and name (equal? name "hash-set")) (string-append "#{" (string-join (map emit-form args) " ") "}")]
       [(and name (equal? name "quote")) (string-append "'" (emit-form (first args)))]
       [(and name (equal? name "syntax-quote")) (string-append "`" (emit-form (first args)))]
       [(and name (equal? name "unquote")) (string-append "~" (emit-form (first args)))]
       [(and name (equal? name "unquote-splicing")) (string-append "~@" (emit-form (first args)))]
       [(and name (equal? name "deref")) (string-append "@" (emit-form (first args)))]
       [(and name (equal? name "var")) (string-append "#'" (emit-form (first args)))]
       [(and name (equal? name "regex")) (string-append "#" (emit-form (first args)))]
       [(and name (equal? name "with-meta"))
        ;; args = [target meta]; emit ^meta target
        (string-append "^" (emit-form (second args)) " " (emit-form (first args)))]
       [(and name (equal? name "fn*")) (string-append "#(" (string-join (map emit-form args) " ") ")")]
       [(and name (string-prefix? name "#"))
        ;; dispatch/discard/host-expr: emit as CALLEE form...
        (string-append name " " (string-join (map emit-form args) " "))]
       [name (string-append "(" name (if (null? args) "" (string-append " " (string-join (map emit-form args) " "))) ")")]
       [else (string-append "(" (emit-form callee) " " (string-join (map emit-form args) " ") ")")])]))

;; ── Functions ────────────────────────────────────────────────────────

(define (emit-fn uir)
  (define name (uir-fn-name uir))
  (define params (uir-fn-params uir))
  (define params-str
    (string-join (map (λ (p) (cond [(uir-symbol? p) (uir-symbol-name p)]
                                    [(uir-typed-param? p) (uir-symbol-name (uir-typed-param-name p))]
                                    [else (emit-form p)]))
                      params)
                 " "))
  (define body-str (emit-body (uir-fn-body uir)))
  (cond
    [(and (uir-effect-row? (uir-fn-effects uir)) (uir-symbol? name))
     ;; attach the row in the defn attr-map slot: the outer-^ shape is
     ;; dropped by the reader, so Jolt (and Clojure) keep only this one.
     (string-append "(defn " (uir-symbol-name name)
                    " {:__effects__ "
                    (render-effect-row 'clojure (uir-fn-effects uir))
                    "}"
                    " [" params-str "] " body-str ")")]
    [(uir-symbol? name)
     (string-append "(defn " (uir-symbol-name name) " [" params-str "] " body-str ")")]
    [else
     (string-append "(fn [" params-str "] " body-str ")")]))

(define (emit-body body)
  (cond
    [(uir-block? body) (string-join (map emit-form (uir-block-stmts body)) " ")]
    [(uir-null? body) ""]
    [else (emit-form body)]))

;; ── Classes / structs / records ──────────────────────────────────────

;; A Racket `struct` / Python `class` lowers to uir-class. Clojure's closest
;; record type is defrecord; a non-empty super list or method list is a
;; best-effort (methods lower to plain fns, inheritance to a comment).
(define (emit-class uir)
  (define name (if (uir-symbol? (uir-class-name uir))
                   (uir-symbol-name (uir-class-name uir))
                   (emit-form (uir-class-name uir))))
  (define fields (uir-class-fields uir))
  (define methods (uir-class-methods uir))
  (define super (uir-class-super uir))
  (define field-strs
    (map (λ (f) (if (uir-field? f)
                    (emit-form (uir-field-name f))
                    (emit-form f)))
         fields))
  (define super-comment
    (if (null? super) "" (format "\n; extends: ~a" (string-join (map emit-form super) " "))))
  (define rec (string-append "(defrecord " name " [" (string-join field-strs " ") "])"
                             super-comment))
  (define method-strs (filter values (map (λ (m) (emit-method m)) methods)))
  (if (null? method-strs)
      rec
      (string-append rec "\n" (string-join method-strs "\n"))))

;; A method becomes a plain defn (receiver dropped; Jolt has no classes).
(define (emit-method uir)
  (define name (uir-method-name uir))
  (define params (uir-method-params uir))
  (define params-str
    (string-join (map (λ (p) (cond [(uir-symbol? p) (uir-symbol-name p)]
                                    [(uir-typed-param? p) (uir-symbol-name (uir-typed-param-name p))]
                                    [else (emit-form p)]))
                      params)
                 " "))
  (string-append "(defn " (emit-form name) " [" params-str "] "
                 (emit-body (uir-method-body uir)) ")"))

(define (emit-struct uir)
  (define name (uir-struct-name uir))
  (define fields (uir-struct-fields uir))
  (string-append "(defrecord " (emit-form name) " ["
                 (string-join (map (λ (f) (if (uir-field? f) (emit-form (uir-field-name f)) (emit-form f)))
                                  fields)
                              " ")
                 "])"))

(define (emit-enum uir)
  ;; Clojure has no enum; emit a def of the variants as a vector of keywords.
  (define name (uir-enum-name uir))
  (define variants (uir-enum-variants uir))
  (string-append "(def " (emit-form name) " ["
                 (string-join (map (λ (v) (format ":~a" (emit-form (uir-enum-variant-name v)))) variants) " ")
                 "])"))

;; ── Access / indexing ────────────────────────────────────────────────

(define (emit-get uir)
  (define base-str (emit-form (uir-get-base uir)))
  (define field (uir-get-field uir))
  (cond
    [(and (uir-string? field) (clj-symbol-name? (uir-string-value field)))
     (string-append "(.-" (uir-string-value field) " " base-str ")")]
    [(uir-string? field)
     (string-append "(get " base-str " " (emit-form field) ")")]
    [(uir-list? field)
     ;; subscript/slice: (nth base idx).
     (string-append "(nth " base-str " "
                    (emit-form (first (uir-list-items field))) ")")]
    [(uir-null? field)
     (string-append "(get " base-str " nil)")]
    [else
     (string-append "(get " base-str " " (emit-form field) ")")]))

(define (emit-new uir)
  (define cls (emit-form (uir-new-class uir)))
  (define args (uir-new-args uir))
  (string-append "(" cls "." (if (null? args) "" (string-append " " (string-join (map emit-form args) " "))) ")"))

;; ── Control flow ─────────────────────────────────────────────────────

(define (emit-for-each uir)
  (string-append "(doseq [" (emit-form (uir-for-each-var uir)) " "
                 (emit-form (uir-for-each-iterable uir)) "] "
                 (emit-body (uir-for-each-body uir)) ")"))

(define (emit-while uir)
  (string-append "(while " (emit-form (uir-while-test uir)) " "
                 (emit-body (uir-while-body uir)) ")"))

(define (emit-try uir)
  (define body-str (emit-body (uir-try-body uir)))
  (define catches-str
    (string-join
     (map (λ (cat)
            (define exc-type (car cat))
            (define exc-name (cadr cat))
            (define handler-body (caddr cat))
            (define type-str (if (and exc-type (not (uir-null? exc-type)))
                                 (emit-form exc-type)
                                 "Exception"))
            (define name-str (if (and exc-name (not (uir-null? exc-name)))
                                 (if (uir-var? exc-name)
                                     (uir-symbol-name (uir-var-name exc-name))
                                     (emit-form exc-name))
                                 "_"))
            (string-append "(catch " type-str " " name-str " "
                           (emit-body handler-body) ")"))
          (uir-try-catches uir))
     " "))
  (define finally-str
    (if (uir-try-finally-body uir)
        (string-append "(finally " (emit-body (uir-try-finally-body uir)) ")")
        ""))
  (string-append "(try " body-str
                 (if (string=? catches-str "") "" (string-append " " catches-str))
                 (if (string=? finally-str "") "" (string-append " " finally-str))
                 ")"))

(define (emit-with uir)
  ;; Python `with ctx as x` → Clojure `with-open` (closest resource-managing form).
  (define bindings
    (string-join
     (for/list ([item (uir-with-items uir)])
       (define ctx-str (emit-form (car item)))
       (if (cadr item)
           (string-append (emit-form (cadr item)) " " ctx-str)
           (string-append "_ " ctx-str)))
     " "))
  (string-append "(with-open [" bindings "] " (emit-body (uir-with-body uir)) ")"))

;; ── Match / patterns ─────────────────────────────────────────────────

(define (emit-match uir)
  ;; core.match-style call: (match subject [pat] body ...).
  (string-append "(match " (emit-form (uir-match-subject uir))
                 (string-join
                  (map (λ (c) (string-append " " (emit-case c)))
                       (uir-match-cases uir))
                  " ")
                 ")"))

(define (emit-case uir)
  (define pat (uir-case-pattern uir))
  (define guard (uir-case-guard uir))
  (define body (uir-case-body uir))
  (define guard-str (if (and guard (not (uir-null? guard)))
                        (string-append " :when " (emit-form guard))
                        ""))
  (string-append "[" (emit-pattern pat) guard-str "] " (emit-body body)))

(define (emit-pattern p)
  (cond
    [(uir-pat-literal? p) (emit-form (uir-pat-literal-value p))]
    [(uir-pat-capture? p) (emit-form (uir-pat-capture-name p))]
    [(uir-pat-wildcard? p) "_"]
    [(uir-pat-value? p) (emit-form (uir-pat-value-path p))]
    [(uir-pat-or? p)
     (string-append "(:or " (string-join (map emit-pattern (uir-pat-or-alts p)) " ") ")")]
    [(uir-pat-as? p)
     (string-append "(:as " (emit-pattern (uir-pat-as-pattern p))
                    (if (uir-pat-as-name p) (string-append " " (emit-form (uir-pat-as-name p))) "")
                    ")")]
    [(uir-pat-sequence? p)
     (string-append "[" (string-join (map emit-pattern (uir-pat-sequence-elements p)) " ") "]")]
    [(uir-pat-star? p)
     (string-append "(:* " (emit-form (uir-pat-star-name p)) ")")]
    [(uir-pat-mapping? p)
     (string-append "{:keys ["
                    (string-join (map (λ (e) (emit-pattern (cdr e))) (uir-pat-mapping-entries p)) " ")
                    "]}")]
    [(uir-pat-double-star? p)
     (string-append "(:** " (emit-form (uir-pat-double-star-name p)) ")")]
    [(uir-pat-class? p)
     (string-append "(" (emit-form (uir-pat-class-cls p))
                    (string-join (map emit-pattern (uir-pat-class-positional p)) " ")
                    ")")]
    [(uir-pat-group? p) (emit-pattern (uir-pat-group-pattern p))]
    [else (format "?~a" (uir-tag p))]))

(module+ main
  (displayln "racklr/emit-clojure — UIR → Clojure text emitter loaded."))
