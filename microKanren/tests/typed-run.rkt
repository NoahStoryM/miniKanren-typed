#lang typed/racket/base

;; Tests for post-goal type annotations on microKanren run / run*.

(require typed/rackunit
         "../main.rkt")

(define-type Count Integer)

;; Unannotated and bare built-in Any preserve legacy symbolic behavior and shape.
(check-equal? (run 1 (q) (== q q)) '(_.0))
(check-equal? (run* (q) (== q q)) '(_.0))
(check-equal? (run 1 ([q : Any]) (== q q)) '(_.0))
(check-equal? (run* ([q : Any]) (== q q)) '(_.0))
(check-equal? (run 0 ([q : Integer]) (== q 42)) '())

;; Ground scalar values, booleans (including #f), and lexical type aliases.
(check-equal? (run* ([q : Count]) (== q 42)) '(42))
(check-equal? (run* ([q : Integer]) (== q 'nope)) '())
(check-equal? (run* ([q : Boolean]) (== q #f)) '(#f))
(check-equal? (run* ([q : String]) (== q "hi")) '("hi"))

;; Mixed binders check annotated variables while preserving first-variable reification.
(check-equal? (run 1 (x [y : Count]) (== x y) (== y 42)) '(42))
(check-equal? (run* (x [y : Integer]) (== x 'tag) (== y 42)) '(tag))
(check-equal? (run* (x [y : Integer]) (== x 'tag) (== y 'bad)) '())
(check-equal? (run* ([x : Integer] [y : Any]) (== x 42)) '(42))

;; Compatible and incompatible aliases when ground vs. unresolved.
(check-equal? (run* ([x : Integer] [y : Integer]) (== x y)) '())
(check-equal? (run* ([x : Integer] [y : Integer]) (== x y) (== y 42)) '(42))
(check-equal? (run* ([x : Integer] [y : String]) (== x y)) '())
(check-equal? (run* ([x : Integer] [y : String]) (== x y) (== y 42)) '())

;; Unbound variables vs. genuine placeholder-like symbols.
(check-equal? (run* ([q : Integer]) (== q q)) '())
(check-equal? (run* ([q : Symbol]) (== q q)) '())
(check-equal? (run 1 ([q : Symbol]) (== q '_.0)) '(_.0))
(check-equal? (run* ([q : Symbol]) (== q '_.0)) '(_.0))

;; Invalid first branch does not consume the n=1 answer budget.
(check-equal? (run 1 ([q : Integer])
                (conde
                  [(== q 'bad)]
                  [(== q 42)]))
              '(42))

;; Nested ground terms, nested unbound rejection, cyclic rejection, and finite sharing.
(check-equal? (run 1 ([q : (Listof Integer)]) (== q '(1 2))) '((1 2)))
(check-equal? (run* ([q : (Pair Integer String)]) (== q (cons 1 "a"))) '((1 . "a")))
(check-equal? (run 1 ([q : (Listof Any)]) (fresh (x) (== q (list x)))) '())
(check-equal? (run 1 ([q : (Listof Integer)]) (== q (cons 1 q))) '())
(check-equal? (run 1 ([q : (Listof Integer)] y)
                (== q (cons 1 y))
                (== y (cons 2 q)))
              '())
(check-equal? (run* ([q : (Listof (Listof Integer))])
                (fresh (x) (== x '(1)) (== q (list x x))))
              '(((1) (1))))

;; Predicate check preserves the fresh-variable counter in State.
(let ([states (stream->list
               (call/goal
                (fresh (x y)
                  (== x 42)
                  ((predicate->relation (make-predicate Integer)) x))))])
  (check-equal? (length states) 1)
  (check-equal? (cdr (car states)) 2))

;; Cross-module lexical alias resolution and shadowed Any binding.
(module caller typed/racket/base
  (require typed/rackunit
           "../main.rkt")
  (define-type Count Symbol)
  (define-type Any Integer)
  (check-equal? (run* ([q : Count]) (== q 'token)) '(token))
  (check-equal? (run* ([q : Any]) (== q 'nope)) '())
  (check-equal? (run 1 ([q : Any]) (== q 7)) '(7)))
(require 'caller)
