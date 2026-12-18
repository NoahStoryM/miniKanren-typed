#lang typed/racket/base

;; Tests for the opt-in TRS2 boundary-checked query module (checked.rkt).
;; Covers static type precision, ground scalar narrowing, #f as Boolean,
;; genuine '_0 vs unbound variables, aliases/sharing, pre-limit filtering,
;; n = 0 laziness, tail non-forcing, conda boundary semantics, and
;; compile-time rejection of unsupported domain types.

(require (except-in typed/rackunit fail)
         "../main.rkt"
         "../checked.rkt")

;; 1. Static type precision and answer shapes (no cast)

(: bare-ints (Listof Integer))
(define bare-ints
  (run*/checked [x : Integer]
    (conde
      [(== x 10)]
      [(== x 'nope)]
      [(== x 32)])))
(check-equal? bare-ints '(10 32))
(check-equal? (apply + bare-ints) 42)

;; Single-binder list form preserves 1-element tuple shape: (Listof (List Integer))
(: single-tuple-ints (Listof (List Integer)))
(define single-tuple-ints
  (run*/checked ([x : Integer])
    (conde
      [(== x 42)]
      [(== x "not-an-int")])))
(check-equal? single-tuple-ints '((42)))
(check-equal? (map (λ ([row : (List Integer)]) (add1 (car row))) single-tuple-ints)
              '(43))

;; Multi-binder list form: (Listof (List Integer String))
(: pair-answers (Listof (List Integer String)))
(define pair-answers
  (run*/checked ([x : Integer] [y : String])
    (conde
      [(== x 1) (== y "one")]
      [(== x 'bad) (== y "skip")]
      [(== x 2) (== y 'skip)]
      [(== x 3) (== y "three")])))
(check-equal? pair-answers '((1 "one") (3 "three")))
(check-equal? (map (λ ([row : (List Integer String)])
                     (string-append (cadr row) ":" (number->string (car row))))
                   pair-answers)
              '("one:1" "three:3"))

;; 2. Goal body still receives Var (not host scalar type)

(: bind-42 (→ Var Goal))
(define (bind-42 v)
  (== v 42))

(check-equal?
 (run*/checked [x : Integer]
   (bind-42 x))
 '(42))

;; Unifying x with a non-Integer inside the goal body still typechecks
;; because x is a Var; the mismatch is rejected at the query boundary.
(check-equal?
 (run*/checked [x : Integer]
   (== x 'apple))
 '())

;; 3. #f is a valid Boolean answer, not a rejection sentinel

(: bare-bools (Listof Boolean))
(define bare-bools
  (run*/checked [b : Boolean]
    (conde
      [(== b #f)]
      [(== b 'not-a-bool)]
      [(== b #t)])))
(check-equal? bare-bools '(#f #t))
(check-equal? (map not bare-bools) '(#t #f))

(: tuple-bools (Listof (List Boolean)))
(define tuple-bools
  (run*/checked ([b : Boolean])
    (== b #f)))
(check-equal? tuple-bools '((#f)))

(: multi-bool-int (Listof (List Boolean Integer)))
(define multi-bool-int
  (run*/checked ([b : Boolean] [n : Integer])
    (conde
      [(== b #f) (== n 0)]
      [(== b #f) (== n 'bad)]
      [(== b #t) (== n 1)])))
(check-equal? multi-bool-int '((#f 0) (#t 1)))

;; 4. Genuine ground symbol '_0 vs unbound variable

(: sym-answers (Listof Symbol))
(define sym-answers
  (run*/checked [x : Symbol]
    (conde
      [succeed]          ; unbound Var -> must be rejected
      [(== x '_0)]       ; genuine Symbol '_0 -> must be accepted
      [(== x 123)]       ; non-Symbol -> rejected
      [(== x 'pea)])))
(check-equal? sym-answers '(_0 pea))

(check-equal?
 (run*/checked [x : Symbol]
   succeed)
 '())

(check-equal?
 (run*/checked ([x : Symbol])
   (== x '_0))
 '((_0)))

;; 5. Unbound variables, aliases, and shared variables

;; Incompatible unbound alias: must be rejected
(check-equal?
 (run*/checked ([x : Integer] [y : String])
   (== x y))
 '())

;; Compatible unbound alias: still unbound, so must be rejected
(check-equal?
 (run*/checked ([x : Integer] [y : Integer])
   (== x y))
 '())

;; Incompatible grounded alias: rejected because y is not a String
(check-equal?
 (run*/checked ([x : Integer] [y : String])
   (== x y)
   (== y 42))
 '())

;; Compatible grounded shared variable: accepted through walk
(check-equal?
 (run*/checked ([x : Integer] [y : Integer])
   (== x y)
   (== y 42))
 '((42 42)))

;; Shared variable grounded via an intermediate fresh variable
(check-equal?
 (run*/checked ([x : Integer] [y : Integer])
   (fresh (z)
     (== x z)
     (== z y)
     (== z 7)))
 '((7 7)))

;; Structured pair value is rejected by scalar checks
(check-equal?
 (run*/checked [x : Integer]
   (== x (cons 1 2)))
 '())

;; 6. Whitelisted scalar types coverage

(check-equal? (run*/checked [x : Natural] (conde [(== x -1)] [(== x 0)] [(== x 5)])) '(0 5))
(check-equal? (run*/checked [x : Positive-Integer] (conde [(== x 0)] [(== x 3)])) '(3))
(check-equal? (run*/checked [x : Exact-Positive-Integer] (conde [(== x 0)] [(== x 4)])) '(4))
(check-equal? (run*/checked [x : Flonum] (conde [(== x 1)] [(== x 1.5)])) '(1.5))
(check-equal? (run*/checked [x : Real] (conde [(== x 1+2i)] [(== x -3.5)] [(== x 2)])) '(-3.5 2))
(check-equal? (run*/checked [x : Number] (conde [(== x "hi")] [(== x 1+2i)])) '(1+2i))
(check-equal? (run*/checked [x : Char] (conde [(== x "a")] [(== x #\a)])) '(#\a))
(check-equal? (run*/checked [x : Bytes] (conde [(== x "a")] [(== x #"a")])) '(#"a"))
(check-equal? (run*/checked [x : Keyword] (conde [(== x 'k)] [(== x '#:k)])) '(#:k))
(check-equal? (run*/checked [x : Null] (conde [(== x '(1))] [(== x '())])) '(()))

;; 7. Filtering before counting (rejected answer does not exhaust budget)

(check-equal?
 (run/checked 1 [x : Integer]
   (conde
     [(== x 'apple)]
     [(== x 42)]))
 '(42))

(check-equal?
 (run/checked 1 ([x : Integer])
   (conde
     [(== x 'apple)]
     [(== x 42)]))
 '((42)))

(defrel (mixed-stream x)
  (conde
    [(== x 'bad1)]
    [(== x 1)]
    [(== x 'bad2)]
    [(== x 2)]
    [(== x 3)]))

(check-equal? (run/checked 1 [x : Integer] (mixed-stream x)) '(1))
(check-equal? (run/checked 2 [x : Integer] (mixed-stream x)) '(1 2))
(check-equal? (run*/checked [x : Integer] (mixed-stream x)) '(1 2 3))

;; 8. n = 0 does not start the search

(let ([started? : Boolean #f])
  (: guarded-goal Goal)
  (define (guarded-goal s)
    (set! started? #t)
    (stream s))
  (check-equal? (run/checked 0 [x : Integer] guarded-goal) '())
  (check-false started?)
  (check-equal? (run/checked 0 ([x : Integer] [y : String]) guarded-goal) '())
  (check-false started?))

;; 9. Tail after the last accepted answer is not forced

(let ([tail-forced? : Boolean #f])
  (: one-good-then-trap (→ Var Goal))
  (define ((one-good-then-trap x) s)
    (let ([bad-s (unify x 'apple s)]
          [good-s (unify x 42 s)])
      (if (and bad-s good-s)
          (stream-cons
           bad-s
           (stream-cons
            good-s
            (stream-lazy
             (begin
               (set! tail-forced? #t)
               empty-stream))))
          empty-stream)))
  (check-equal? (run/checked 1 [x : Integer] (one-good-then-trap x)) '(42))
  (check-false tail-forced?))

;; Same check for n = 2: tail after the 2nd accepted answer is not forced
(let ([tail-forced? : Boolean #f])
  (: two-good-then-trap (→ Var Goal))
  (define ((two-good-then-trap x) s)
    (let ([s1 (unify x 1 s)]
          [s-bad (unify x 'nope s)]
          [s2 (unify x 2 s)])
      (if (and s1 s-bad s2)
          (stream-cons
           s1
           (stream-cons
            s-bad
            (stream-cons
             s2
             (stream-lazy
              (begin
                (set! tail-forced? #t)
                empty-stream)))))
          empty-stream)))
  (check-equal? (run/checked 2 ([x : Integer]) (two-good-then-trap x)) '((1) (2)))
  (check-false tail-forced?))

;; 10. conda semantics: boundary checking does NOT backtrack committed branches

;; conda commits to the first branch (== x 'apple); the boundary Integer check
;; then rejects 'apple and does NOT backtrack to (== x 42).
(check-equal?
 (run*/checked [x : Integer]
   (conda
     [(== x 'apple)]
     [(== x 42)]))
 '())

;; When the committed branch itself satisfies the scalar check, it succeeds.
(check-equal?
 (run*/checked [x : Integer]
   (conda
     [(== x 42)]
     [(== x 'apple)]))
 '(42))

;; 11. Legacy run / run* / fresh / defrel remain unchanged alongside run/checked

(check-equal? (run* q (== q 'pea)) '(pea))
(check-equal? (run* (q) (== q 'pea)) '((pea)))
(check-equal? (run* q succeed) '(_0))
(check-equal? (run* q (fresh (x) (== x 'pea) (== q x))) '(pea))

;; 12. Compile-time rejection of unsupported domain types & invalid binder lists

(module+ test
  (require (only-in racket/base exn:fail:syntax?))
  (define test-ns (make-base-namespace))
  (parameterize ([current-namespace test-ns])
    (namespace-require 'typed/racket/base)
    (namespace-require 'typed/miniKanren/trs2)
    (namespace-require 'typed/miniKanren/trs2/checked))
  (define-syntax-rule (check-syntax-error expr)
    (check-exn
     exn:fail:syntax?
     (λ ()
       (parameterize ([current-namespace test-ns])
         (expand 'expr)))))

  (check-syntax-error (run*/checked [x : (Listof Integer)] (== x '(1))))
  (check-syntax-error (run*/checked ([x : (Pair Integer String)]) (== x '(1 . "a"))))
  (check-syntax-error (run*/checked ([x : (U Integer String)]) (== x 1)))
  (check-syntax-error (run*/checked [x : Var] succeed))
  (check-syntax-error (run*/checked [x : Term] succeed))
  (check-syntax-error (run*/checked [x : Any] succeed))
  (check-syntax-error (run*/checked ([x : Integer] [x : String]) succeed))
  (check-syntax-error (run*/checked () succeed)))
