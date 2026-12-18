#lang typed/racket/base

;; Opt-in boundary-checked query forms for TRS2 miniKanren.
;;
;; Implements run/checked and run*/checked on top of typed/miniKanren/trs2/main
;; without modifying the book-derived core.  See checked.md and issue #21 for
;; semantics, supported scalar domains, and explicit non-goals.

(require (for-syntax racket/base
                     racket/syntax
                     syntax/parse)
         "main.rkt")

(provide run/checked
         run*/checked)

(struct (a) accepted ([value : a]))

;; Collect up to n accepted answers (or all when n is #f) from g.
;; Filtering happens before counting, n = 0 does not start the search,
;; and the tail after the last accepted answer is not forced.
(: collect-checked
   (∀ (a) (→ (Option Natural)
             Goal
             (→ Substitution (Option (accepted a)))
             (Listof a))))
(define (collect-checked n g check)
  (define (collect [limit : (Option Positive-Integer)]) : (Listof a)
    (let loop : (Listof a) ([n : (Option Positive-Integer) limit]
                            [s-inf : (Streamof Substitution) (g empty-s)])
      (cond
        [(stream-empty? s-inf) '()]
        [else
         (define a (stream-first s-inf))
         (if (pause? a)
             (loop n (stream-rest s-inf))
             (let ([res (check a)])
               (if res
                   (let ([val (accepted-value res)])
                     (if n
                         (let ([next (sub1 n)])
                           (if (zero? next)
                               (list val)
                               (cons val (loop next (stream-rest s-inf)))))
                         (cons val (loop #f (stream-rest s-inf)))))
                   (loop n (stream-rest s-inf)))))])))
  (cond
    [(not n) (collect #f)]
    [(zero? n) '()]
    [else (collect n)]))

(begin-for-syntax
  (define (scalar-type->spec type-stx)
    (syntax-parse type-stx
      #:datum-literals (Boolean Number Real Integer Natural
                        Positive-Integer Exact-Positive-Integer Flonum
                        Char Bytes String Keyword Null Symbol)
      [Boolean                (values #'Boolean                #'boolean?)]
      [Number                 (values #'Number                 #'number?)]
      [Real                   (values #'Real                   #'real?)]
      [Integer                (values #'Integer                #'exact-integer?)]
      [Natural                (values #'Natural                #'exact-nonnegative-integer?)]
      [Positive-Integer       (values #'Positive-Integer       #'exact-positive-integer?)]
      [Exact-Positive-Integer (values #'Exact-Positive-Integer #'exact-positive-integer?)]
      [Flonum                 (values #'Flonum                 #'flonum?)]
      [Char                   (values #'Char                   #'char?)]
      [Bytes                  (values #'Bytes                  #'bytes?)]
      [String                 (values #'String                 #'string?)]
      [Keyword                (values #'Keyword                #'keyword?)]
      [Null                   (values #'Null                   #'null?)]
      [Symbol                 (values #'Symbol                 #'symbol?)]
      [_
       (raise-syntax-error
        'run/checked
        (string-append
         "unsupported checked domain type; expected a whitelisted scalar type "
         "(Boolean, Number, Real, Integer, Natural, Positive-Integer, "
         "Exact-Positive-Integer, Flonum, Char, Bytes, String, Keyword, "
         "Null, or Symbol)")
        type-stx)]))

  (define (build-checks s-id vars preds vals body-stx)
    (if (null? vars)
        body-stx
        (with-syntax ([s s-id]
                      [x (car vars)]
                      [p (car preds)]
                      [v (car vals)]
                      [rest (build-checks s-id (cdr vars) (cdr preds) (cdr vals) body-stx)])
          #'(let ([v (walk x s)])
              (if (p v) rest #f))))))

(define-syntax (run/checked stx)
  (syntax-parse stx
    #:datum-literals (:)
    ;; Bare single binder: (run/checked n [x : T] g ...) -> (Listof T)
    [(_ n:expr [x:id : T] g:expr ...)
     (define-values (type-stx pred-stx) (scalar-type->spec #'T))
     (with-syntax ([T-canon type-stx]
                   [pred pred-stx]
                   [v (generate-temporary #'x)]
                   [s (generate-temporary #'s)])
       #'(let ([x : Var (var 'x)])
           (collect-checked
            n
            (conj g ...)
            (λ ([s : Substitution]) : (Option (accepted T-canon))
              (let ([v (walk x s)])
                (if (pred v)
                    (accepted v)
                    #f))))))]
    ;; Binder list (1+ binders): (run/checked n ([x : T] ...+) g ...) -> (Listof (List T ...))
    [(_ n:expr ([x:id : T] ...+) g:expr ...)
     (define xs (syntax->list #'(x ...)))
     (define dup (check-duplicate-identifier xs))
     (when dup
       (raise-syntax-error 'run/checked "duplicate query variable" stx dup))
     (define-values (canon-types preds)
       (for/lists (ts ps)
                  ([t (in-list (syntax->list #'(T ...)))])
         (scalar-type->spec t)))
     (define vals (for/list ([x-id (in-list xs)]) (generate-temporary x-id)))
     (define s-id (generate-temporary #'s))
     (with-syntax* ([(T-canon ...) canon-types]
                    [(v ...) vals]
                    [s s-id]
                    [check-body (build-checks s-id xs preds vals #'(accepted (list v ...)))])
       #'(let ([x : Var (var 'x)] ...)
           (collect-checked
            n
            (conj g ...)
            (λ ([s : Substitution]) : (Option (accepted (List T-canon ...)))
              check-body))))]))

(define-syntax (run*/checked stx)
  (syntax-parse stx
    [(_ binders g:expr ...)
     (syntax/loc stx
       (run/checked #f binders g ...))]))
