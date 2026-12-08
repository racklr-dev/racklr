#lang racket

;; emit-clojure 100% emission: every UIR node kind a front end can lower
;; renders as Clojure source with no `?tag` fallback. Built directly from UIR
;; (no grammar dependency), covering the node kinds beyond the Clojure-native
;; round trip: module/import/export, class/field/method, get (attribute and
;; index), method calls, and the statement/expression kinds the Python and
;; Racket front ends produce.

(require rackunit
         racklr/uir
         racklr/emit-clojure)

(define (sym s) (uir-symbol s))
(define (var s) (uir-var (sym s)))
(define (str s) (uir-string s))
(define (num n) (uir-number (number->string n)))

;; ── Module / import / export ────────────────────────────────────────

(check-equal?
 (emit-clojure
  (uir-module (sym "foo.core")
              (list (uir-import (str "bar.util") '()))
              (list (uir-export (list (sym "x"))))
              (uir-block (list (uir-set! (sym "x") (num 1))))))
 "(ns foo.core\n  (:require\n    [bar.util]))\n; export: x\n(def x 1)"
 "module renders an ns form with :require and an export comment")

;; ── Class / struct / field ──────────────────────────────────────────

(check-equal?
 (emit-clojure (uir-class (sym "Point") '()
                          (list (uir-field (sym "x") #f #f)
                                (uir-field (sym "y") #f #f))
                          '()))
 "(defrecord Point [x y])"
 "a field-bearing class renders as defrecord")

;; ── Method calls and attribute access ───────────────────────────────

(check-equal?
 (emit-clojure (uir-call (uir-get (var "toks") (str "append")) (list (var "c"))))
 "(.append toks c)"
 "a method call renders as (.method base args)")

(check-equal?
 (emit-clojure (uir-get (var "p") (str "x")))
 "(.-x p)"
 "attribute access renders as (.-field base)")

(check-equal?
 (emit-clojure (uir-get (var "ns") (var "i")))
 "(get ns i)"
 "indexing renders as (get base index)")

;; ── Statements ──────────────────────────────────────────────────────

(check-equal?
 (emit-clojure (uir-for-each (var "n") (var "ns")
                             (uir-call (sym "f") (list (var "n")))
                             (uir-null)))
 "(doseq [n ns] (f n))"
 "for-each renders as doseq")

(check-equal?
 (emit-clojure (uir-while (var "ok") (uir-call (sym "tick") '()) (uir-null)))
 "(while ok (tick))"
 "while renders as clojure.core/while")

(check-equal?
 (emit-clojure
  (uir-try (uir-call (sym "risky") '())
           (list (list (sym "Exception") (var "e")
                       (uir-call (sym "handle") (list (var "e")))))
           #f
           (uir-call (sym "cleanup") '())))
 "(try (risky) (catch Exception e (handle e)) (finally (cleanup)))"
 "try renders as try/catch/finally")

(check-equal?
 (emit-clojure (uir-paren (uir-call (sym "f") '())))
 "(f)"
 "paren renders as its inner form")

(check-equal?
 (emit-clojure (uir-new (sym "Point") (list (num 1) (num 2))))
 "(Point. 1 2)"
 "new renders as (Class. args)")

(check-equal?
 (emit-clojure (uir-index (var "xs") (num 0)))
 "(nth xs 0)"
 "index renders as (nth base idx)")

(check-equal?
 (emit-clojure (uir-walrus (sym "x") (num 1)))
 "(let [x 1] x)"
 "walrus renders as a let binding its name")

(check-equal?
 (emit-clojure (uir-type-alias (sym "T") '() (sym "int")))
 "(def T int)"
 "type-alias renders as a def")

(check-equal?
 (emit-clojure (uir-yield (num 1) #f))
 "(yield 1)"
 "yield renders as a yield call")

;; ── No-fallback sweep over the racklr compiler corpus ───────────────

(require racklr/compiler-uir)

(define handled-tags
  '(null bool number string fstring symbol var list record call fn let if block
    return set! ann-set! walrus module import export class field method get
    for-each while try with await yield decorated paren typed-param type-alias
    new index spread char named-arg ascribe implicit-ref type-params import-alias
    enum enum-variant struct match case
    pat-literal pat-capture pat-wildcard pat-value pat-or pat-as pat-sequence
    pat-star pat-mapping pat-double-star pat-class pat-group))

(define (collect-unhandled node acc)
  (cond
    [(struct? node)
     (define a* (if (and (uir? node) (not (member (uir-tag node) handled-tags)))
                    (cons (uir-tag node) acc)
                    acc))
     (for/fold ([a a*]) ([f (in-list (cdr (vector->list (struct->vector node))))])
       (collect-unhandled f a))]
    [(pair? node) (collect-unhandled (cdr node) (collect-unhandled (car node) acc))]
    [else acc]))

(define unhandled-in-corpus
  (for/fold ([acc '()]) ([cp (in-list (compiler-programs))])
    (collect-unhandled (cdr cp) acc)))

(check-equal? unhandled-in-corpus '()
              "every node kind in the racklr compiler corpus is emitted, none fall back")

(displayln "All emit-clojure emission tests passed.")
