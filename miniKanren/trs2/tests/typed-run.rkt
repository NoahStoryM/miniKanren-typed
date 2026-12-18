#lang typed/racket/base

;; Tests for post-goal type annotations on TRS2 run / run*.

(require (except-in typed/rackunit fail)
         "../main.rkt")

(define-type Count Integer)

;; Unannotated bare q, list-binder form, and bare built-in Any preserve legacy shape and behavior.
(check-equal? (run* q succeed) '(_0))
(check-equal? (run* (q) succeed) '((_0)))
(check-equal? (run* ([q : Any]) succeed) '((_0)))
(check-equal? (run 0 ([q : Integer]) (== q 42)) '())

;; Ground scalar values, booleans (including #f), and lexical type aliases.
(check-equal? (run* ([q : Count]) (== q 42)) '((42)))
(check-equal? (run 1 ([Count : Count]) (== Count 42)) '((42)))
(check-equal? (run* ([Count : Count] [y : Count]) (== Count y) (== y 42)) '((42 42)))
(check-equal? (run* ([q : Integer]) (== q 'nope)) '())
(check-equal? (run* ([q : Boolean]) (== q #f)) '((#f)))
(check-equal? (run* ([q : String]) (== q "hi")) '(("hi")))

;; Mixed annotated/unannotated and multi-variable binders preserve tuple shape.
(check-equal? (run* ([x : Count] y) (== x y) (== y 42)) '((42 42)))
(check-equal? (run* ([x : Integer] y) (== x 42)) '((42 _0)))
(check-equal? (run* ([x : Integer] [y : String]) (== x 42) (== y "ok")) '((42 "ok")))
(check-equal? (run* ([x : Integer] [y : Any]) (== x 42)) '((42 _0)))

;; Compatible and incompatible aliases when ground vs. unresolved.
(check-equal? (run* ([x : Integer] [y : Integer]) (== x y)) '())
(check-equal? (run* ([x : Integer] [y : Integer]) (== x y) (== y 42)) '((42 42)))
(check-equal? (run* ([x : Integer] [y : String]) (== x y)) '())
(check-equal? (run* ([x : Integer] [y : String]) (== x y) (== y 42)) '())

;; Unbound variables vs. genuine placeholder-like symbols.
(check-equal? (run* ([q : Integer]) succeed) '())
(check-equal? (run* ([q : Symbol]) succeed) '())
(check-equal? (run* ([q : Symbol]) (== q '_0)) '((_0)))

;; Invalid first branch does not consume the n=1 answer budget.
(check-equal? (run 1 ([q : Integer])
                (conde
                  [(== q 'bad)]
                  [(== q 42)]))
              '((42)))

;; Nested ground terms pass; nested unbound variables are rejected.
(check-equal? (run* ([q : (Listof Integer)]) (== q '(1 2))) '(((1 2))))
(check-equal? (run* ([q : (Pair Integer String)]) (== q (cons 1 "a"))) '(((1 . "a"))))
(check-equal? (run* ([q : (Listof Any)]) (fresh (x) (== q (list x)))) '())

;; Committed choice (conda / condu): post-goal rejection does not backtrack.
(check-equal? (run 1 ([q : Integer])
                (conda
                  [(== q 'bad)]
                  [(== q 42)]))
              '())
(check-equal? (run 1 ([q : Integer])
                (condu
                  [(== q 'bad)]
                  [(== q 42)]))
              '())

;; Cross-module lexical alias resolution and shadowed Any binding.
(module caller typed/racket/base
  (require (except-in typed/rackunit fail)
           "../main.rkt")
  (define-type Count Symbol)
  (define-type Any Integer)
  (check-equal? (run* ([q : Count]) (== q 'token)) '((token)))
  (check-equal? (run 1 ([Count : Count]) (== Count 'token)) '((token)))
  (check-equal? (run* ([q : Any]) (== q 'nope)) '())
  (check-equal? (run* ([q : Any]) (== q 7)) '((7))))
(require 'caller)

;; Internal helpers stay private so legacy callers with same-named bindings do not conflict.
(module user-helpers typed/racket/base
  (provide make-relation predicate->relation)
  (define make-relation 'user-relation)
  (: predicate->relation Symbol)
  (define predicate->relation 'user-helper))
(module legacy-caller typed/racket/base
  (require (except-in typed/rackunit fail)
           (submod ".." user-helpers)
           "../main.rkt")
  (check-equal? make-relation 'user-relation)
  (check-equal? (run 1 ([Integer : Integer]) (== Integer 42)) '((42)))
  (check-equal? predicate->relation 'user-helper)
  (check-equal? (run 1 (q) (== q 42)) '((42))))
(require 'legacy-caller)
