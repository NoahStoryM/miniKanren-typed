#lang typed/racket/base

;; miniKanren as implemented in The Reasoned Schemer, first edition,
;; rewritten in Typed Racket.
;;
;; Source: Daniel P. Friedman, William E. Byrd, and Oleg Kiselyov,
;; The Reasoned Schemer, MIT Press, 2005 -- chapter 9 ("Under the Hood")
;; and appendix A ("Connecting the Wires").  The same code is published,
;; without a license, at https://github.com/miniKanren/TheReasonedSchemer.
;; The original code is Copyright (C) 2005 Massachusetts Institute of
;; Technology.  See NOTICE for details and for the changes made here.


(require (for-syntax racket/base syntax/parse))

(provide (except-out (all-defined-out) make-relation predicate->relation))


(define-type Literal (∪ Boolean Number Char Bytes String Keyword Null Symbol))
(define-type Data (∪ Literal (Pair Data Data)))
(define-type Term (∪ Literal Var (Pair Term Term)))
(define-type Substitution (Listof (Pair Var Term)))
(define-type Goal (→ Substitution (Streamof Substitution)))

(struct var ([name : Symbol])
  #:type-name Var
  #:transparent)

(define-predicate data? Data)

(: empty-s Substitution)
(: size-s (→ Substitution Index))
(: ext-s (case→
          (→ Var Data Substitution Substitution)
          (→ Var Term Substitution (Option Substitution))))
(define empty-s '())
(define (size-s s) (length s))
(define (ext-s x v s)
  (and (or (data? v) (not (occurs? x v s)))
       (cons (cons x v) s)))

(: occurs? (→ Var Term Substitution Boolean))
(define (occurs? x v s)
  (let ([v (walk v s)])
    (or (and (var? v)
             (eq? x v))
        (and (pair? v)
             (or (occurs? x (car v) s)
                 (occurs? x (cdr v) s))))))

(: walk (→ Term Substitution Term))
(define (walk v s)
  (cond
    [(var? v)
     (cond
       [(assq v s)
        => (λ (a) (walk (cdr a) s))]
       [else v])]
    [else v]))

(: walk* (→ Term Substitution Term))
(define (walk* v s)
  (let ([v (walk v s)])
    (cond
      [(var? v) v]
      [(pair? v)
       (cons
        (walk* (car v) s)
        (walk* (cdr v) s))]
      [else v])))

(: unify (→ Term Term Substitution (Option Substitution)))
(define (unify v w s)
  (let ([v (walk v s)] [w (walk w s)])
    (cond
      [(eq? v w) s]
      [(var? v) (ext-s v w s)]
      [(var? w) (ext-s w v s)]
      [(and (pair? v) (pair? w))
       (cond
         [(unify (car v) (car w) s)
          => (λ (s) (unify (cdr v) (cdr w) s))]
         [else #f])]
      [(equal? v w) s]
      [else #f])))

(: reify-name (→ Index Symbol))
(define (reify-name n)
  (string->symbol (format "_.~a" n)))

(: reify-s (→ Term Substitution Substitution))
(define (reify-s v s)
  (let ([v (walk v s)])
    (cond
      [(var? v) (ext-s v (reify-name (size-s s)) s)]
      [(pair? v) (reify-s (cdr v) (reify-s (car v) s))]
      [else s])))

(: reify (→ Term Term))
(define (reify v) (walk* v (reify-s v empty-s)))


(define-syntax λF
  (syntax-rules (:)
    [(_ : a body ...)
     (ann (λ () body ...) (Suspension a))]))
(define-syntax-rule (λG (x) body ...)
  (ann (λ (x) body ...) Goal))

(: predicate->relation (→ (→ Term Boolean) (→ Term Goal)))
(define ((predicate->relation p) x)
  (λG (s)
    (define v (walk* x s))
    (if (and (data? v) (p v)) (succeed s) (fail s))))

(define-syntax-rule (make-relation T)
  (predicate->relation (make-predicate T)))

(define-syntax (run stx)
  (syntax-parse stx
    #:datum-literals (:)
    [(_ n^ (x:id) g ...)
     #'(let ([n n^] [x (var 'x)])
         (if (or (not n) (> n 0))
             (map∞ n
                   (λ ([s : Substitution]) (reify (walk* x s)))
                   ((all g ...) empty-s))
             '()))]
    [(_ n^ ([x:id : T]) g ...)
     (if (and (identifier? #'T) (free-identifier=? #'T #'Any))
         #'(run n^ (x) g ...)
         #'(let ([r (make-relation T)])
             (run n^ (x) g ... (r x))))]))
(define-syntax-rule (run* (x) g* ...) (run #f (x) g* ...))

;;; Streams

;; A stream is empty, or an answer followed by the rest of the stream.
;; The rest is either known to be empty, or a suspension that produces
;; it when called.  So a stream with exactly one answer is (list a), and
;; the three cases are told apart by null? on the stream and on its cdr,
;; neither of which looks at the answers.
(define-type (Streamof a) (∪ Null (Pair a (∪ Null (Suspension a)))))
(define-type (Suspension a) (→ (Streamof a)))

;; A stream is accessed only through the following operations; this is
;; the only code that knows how the three cases of Streamof are
;; represented.  An answer is always mature: what is delayed is the rest
;; of the stream, including whether there is any rest at all.
;;
;;   empty-stream      the empty stream
;;   (stream a ...)    the stream of the answers a ...; (stream a) is
;;                     known to end after a
;;   (stream-cons a d) a followed by the stream d, which is evaluated
;;                     only when the rest is asked for
;;   stream-empty?     whether a stream is empty
;;   stream-singleton? whether a nonempty stream is known to end after
;;                     its first answer, without forcing anything
;;   stream-first      the first answer of a nonempty stream
;;   stream-rest       the rest of a nonempty stream, forcing the
;;                     suspension if there is one

(: empty-stream Null)
(define empty-stream '())
(define stream-empty? null?)

(: stream-singleton? (∀ (a) (→ (Pair a (∪ Null (Suspension a))) Boolean)))
(: stream-first      (∀ (a) (→ (Pair a (∪ Null (Suspension a))) a)))
(: stream-rest       (∀ (a) (→ (Pair a (∪ Null (Suspension a))) (Streamof a))))
(define (stream-singleton? a∞) (null? (cdr a∞)))
(define (stream-first a∞) (car a∞))
(define (stream-rest a∞)
  (define f (cdr a∞))
  (if (null? f) empty-stream (f)))

(define-syntax stream
  (syntax-rules ()
    [(_) empty-stream]
    [(_ a) (list a)]
    [(_ a b ...) (stream-cons a (stream b ...))]))
(define-syntax-rule (stream-cons a d) (cons a (λ () d)))


;;; The book's case∞, in terms of the operations above
;;
;; It dispatches on the three cases without forcing anything: f is a
;; suspension that produces the rest when called.  (Looking at
;; (stream-rest a∞) to tell one answer from more would force the rest at
;; once, and then a branch that never answers could block the answers
;; before it.)

(define-syntax-rule
  (case∞ e
    [() on-zero]
    [(a^) on-one]
    [(a f) on-choice])
  (let ([a∞ e])
    (cond
      [(stream-empty? a∞)
       on-zero]
      [(stream-singleton? a∞)
       (define a^ (stream-first a∞))
       on-one]
      [else
       (define a (stream-first a∞))
       (define (f) (stream-rest a∞))
       on-choice])))

(: map∞ (∀ (a b) (→ (Option Integer) (→ a b) (Streamof a) (Listof b))))
(define (map∞ n p a∞)
  (case∞ a∞
    [() '()]
    [(a) (list (p a))]
    [(a f)
     (cons
      (p a)
      (cond
        [(not n) (map∞ n p (f))]
        [(> n 1) (map∞ (sub1 n) p (f))]
        [else '()]))]))

(define succeed (λG (s) (stream s)))
(define fail (λG (s) empty-stream))

(: == (→ Term Term Goal))
(define (== v w)
  (λG (s)
    (cond
      [(unify v w s) => succeed]
      [else (fail s)])))

(define-syntax-rule (fresh (x ...) g ...)
  (λG (s)
    (let ([x (var 'x)] ...)
      ((all g ...) s))))

(define-syntax cond-aux
  (syntax-rules (else)
    [(_ ifer) fail]
    [(_ ifer [else g ...]) (all g ...)]
    [(_ ifer [g ...]) (all g ...)]
    [(_ ifer [g0 g ...] c ...)
     (ifer g0 (all g ...) (cond-aux ifer c ...))]))
(define-syntax-rule (conde c ...) (cond-aux ife c ...))
(define-syntax-rule (condi c ...) (cond-aux ifi c ...))
(define-syntax-rule (conda c ...) (cond-aux ifa c ...))
(define-syntax-rule (condu c ...) (cond-aux ifu c ...))

(define-syntax all-aux
  (syntax-rules ()
    [(_ bnd) succeed]
    [(_ bnd g) g]
    [(_ bnd g0 g ...)
     (let ([g^ g0])
       (λG (s)
         (bnd (g^ s)
              (all-aux bnd g ...))))]))
(define-syntax-rule (all  g ...) (all-aux bind  g ...))
(define-syntax-rule (alli g ...) (all-aux bindi g ...))


(: mplus (∀ (a) (→ (Streamof a) (Suspension a) (Streamof a))))
(define (mplus a∞ f)
  (case∞ a∞
    [() (f)]
    [(a) (stream-cons a (f))]
    [(a f0) (stream-cons a (mplus (f0) f))]))

(: bind (∀ (a) (→ (Streamof a) (→ a (Streamof a)) (Streamof a))))
(define (bind a∞ g)
  (case∞ a∞
    [() empty-stream]
    [(a) (g a)]
    [(a f) (mplus (g a) (λF : a (bind (f) g)))]))

(: mplusi (∀ (a) (→ (Streamof a) (Suspension a) (Streamof a))))
(define (mplusi a∞ f)
  (case∞ a∞
    [() (f)]
    [(a) (stream-cons a (f))]
    [(a f0) (stream-cons a (mplusi (f) f0))]))

(: bindi (∀ (a) (→ (Streamof a) (→ a (Streamof a)) (Streamof a))))
(define (bindi a∞ g)
  (case∞ a∞
    [() empty-stream]
    [(a) (g a)]
    [(a f) (mplusi (g a) (λF : a (bindi (f) g)))]))

(define-syntax-rule (ife g0 g1 g2)
  (λG (s) (mplus ((all g0 g1) s) (λF : Substitution (g2 s)))))

(define-syntax-rule (ifi g0 g1 g2)
  (λG (s) (mplusi ((all g0 g1) s) (λF : Substitution (g2 s)))))

(define-syntax-rule (ifa g0 g1 g2)
  (λG (s)
    (let ([s∞ (g0 s)])
      (case∞ s∞
        [() (g2 s)]
        [(s) (g1 s)]
        [(s f) (bind s∞ g1)]))))

(define-syntax-rule (ifu g0 g1 g2)
  (λG (s)
    (let ([s∞ (g0 s)])
      (case∞ s∞
        [() (g2 s)]
        [(s) (g1 s)]
        [(s f) (g1 s)]))))
