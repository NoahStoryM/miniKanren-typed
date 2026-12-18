#lang scribble/manual

@(require (for-label typed/racket/base
                     typed/miniKanren/trs1)
          scribble/example
          "utils.rkt")

@(define mk-eval
   (make-base-eval #:lang 'typed/racket/base
                   '(require typed/miniKanren/trs1)))
@(define-syntax-rule (mk-examples body ...)
   (examples #:eval mk-eval body ...))

@title[#:tag "trs1"]{First Edition}
@defmodule[typed/miniKanren/trs1 #:packages ("miniKanren-typed")]

This module implements the miniKanren language used in the first
edition of @italic{The Reasoned Schemer} (Friedman, Byrd, and
Kiselyov, MIT Press, 2005).  It keeps the operators of that edition,
including the interleaving forms @racket[condi] and @racket[alli] and
the committed-choice forms @racket[conda] and @racket[condu].  The
types make the structure of the implementation visible: terms,
substitutions, goals, and the lazy streams that carry answers all have
names, and the core operators are exported so that it can be
inspected and tested in isolation.

@section[#:tag "trs1-basis"]{Implementation Basis}

The implementation follows the one described in the first edition:
unification and reification are those of Chapter 9 (``Under the
Hood''), and the stream operators and goal constructors are those of
the appendix ``Connecting the Wires''.  The second edition is a
different language (see @secref["trs2"] and @secref["comparison"]).


The differences from the first edition are:

@itemlist[

@item{@bold{Stream representation.}  The book uses @racket[#f] for
the empty stream and the answer itself for exactly one answer.  Here
the empty stream is @racket['()] and a stream of exactly one answer is
a one-element list, which supports arbitrary answer types.  This preserves the
book's suspension points and search strategies.  See @racket[Streamof]
for the two representations and the book's restrictions on answers.
Streams are accessed only through a small set of operations
(@racket[stream-first], @racket[stream-rest], and so on; see
@secref["trs1-streams"]).  The book's @racket[case∞] is defined in
terms of them, and its @tt{mzero}, @tt{unit}, and @tt{choice} are
written @racket[empty-stream], @racket[(stream a)], and
@racket[(stream-cons a e)], where @racket[e] is the rest itself rather
than a thunk that produces it.}

@item{@bold{Occurs check.}  The book's @racket[ext-s] never checks
for circularity; a separate checked variant is introduced in Chapter 9.
Here @racket[ext-s] always performs the occurs check (skipping it when
the value contains no variables), so @racket[==] is the
@emph{checked} unification and there is no separate checked variant.}

@item{@bold{Spelling.}  @racket[succeed] and @racket[fail] stand for
the book's @tt{#s} and @tt{#u}; @racket[λG] and @racket[λF] are typed
versions of the book's goal and thunk lambdas.  Superscripts become
suffixes: @racket[conde], @racket[condi], @racket[alli], @racket[ife],
and so on.}

@item{@bold{Omissions.}  The helper forms that the book introduces in
passing to explain a point (such as the bounded lambda of Chapter 5 and
@tt{project} of Chapter 9) are not part of the library.}

]

Throughout this section, ``Chapter @italic{n}'' refers to the first
edition.

@section[#:tag "trs1-types"]{Types}

@deftype[Literal]{
The type of atomic values that may appear in a term: booleans,
numbers, characters, byte strings, strings, keywords, symbols, and
@racket['()].  Unification compares literals with @racket[equal?].
}

@deftype[Data]{
The type of ground terms: literals and pairs of ground terms, with no
logic variables anywhere inside.
}

@deftype[Term]{
The type of terms: literals, logic variables (@racket[Var]), and pairs
of terms.  Every argument of @racket[==] is a @racket[Term].
}

@deftogether[(@deftype[Var]
              @defstruct*[var ([name Symbol]) #:transparent])]{
Logic variables.  A variable is identified by the object itself
(@racket[eq?]), not by its name; the name is only for printing.  Two
calls to @racket[var] with the same name produce distinct variables.

@mk-examples[
(define x (var 'x))
(eq? x x)
(eq? (var 'y) (var 'y))
]
}

@defproc[(data? [v Any]) Boolean]{
Recognizes @racket[Data], that is, terms that contain no variables.
}

@deftype[Substitution]{
Defined as @racket[(Listof (Pair Var Term))].  A substitution is a
triangular association list: a variable may be associated with a term
that itself contains variables bound further along the list, and
@racket[walk] follows those links.
}

@deftogether[(@deftypeconstr[(Streamof a)]
              @deftypeconstr[(Suspension a)])]{
The types of lazy streams of answers and their suspensions, defined as:

@racketblock[
(define-type (Streamof a)
  (∪ Null (Pair a (∪ Null (Suspension a)))))
(define-type (Suspension a)
  (→ (Streamof a)))
]

A stream is empty (@racket[Null]), or an answer followed by its rest.
The rest is either known to be empty, so that the stream is the
one-element list @racket[(list a)], or a suspension that produces the
rest when called.  The three cases are built by
@racket[empty-stream], @racket[stream], and @racket[stream-cons].  A
suspension is a thunk that produces a stream when called.

The book uses a different representation: @racket[#f] for the empty
stream, the answer itself for exactly one answer, and an answer paired
with a suspension for the remaining stream.  Expressed in Typed Racket
notation, this is:

@racketblock[
(define-type (Streamof a)
  (∪ False a (Pair a (Suspension a))))
]

The book requires that an answer be neither @racket[#f] nor a pair
whose @racket[cdr] is a procedure, so that the three cases do not
overlap.  Substitutions satisfy this restriction.

The @racket[Streamof] defined above has no such restriction: the
three cases are told apart by @racket[null?] on the stream and on its
@racket[cdr], so Typed Racket can distinguish them for any answer type
without inspecting the answers.

Read element by element, a stream is a list whose answers are all
computed when they are reached and whose rest is delayed: the rest of a
@racket[stream-cons] is produced by a suspension, and only a
@racket[(stream a)] is known to end without calling one.  The operations of
@secref["trs1-streams"] present it in exactly these terms.
}

@deftype[Goal]{
Defined as @racket[(→ Substitution (Streamof Substitution))].  A goal
maps a substitution to the stream of all extensions of it under which
the goal holds.  A goal that fails returns the empty stream.

@mk-examples[
((== 1 1) empty-s)
((== 1 2) empty-s)
]
}

@section[#:tag "trs1-interface"]{Running Programs}

@deftogether[(@defform[(run n (x) goal ...)
                       #:contracts ([n (Option Integer)])]
              @defform[(run* (x) goal ...)])]{
Introduces a fresh variable @racket[x], optionally written @racket[[x : T]] in the
binder list, runs the conjunction of the
@racket[goal]s from the empty substitution, and returns a list of at
most @racket[n] values of @racket[x], each fully @racket[reify]d.
When @racket[n] is @racket[#f], all values are returned, and the
computation diverges if there are infinitely many.  @racket[run*] is
@racket[(run #f (x) goal ...)].  (Chapter 1.)

Unassociated variables in an answer are reified as the symbols
@racket['_.0], @racket['_.1], and so on, in order of first appearance.

An annotation adds a goal @emph{after} the query's own goals and
before counting or reifying answers. The bound variable is still a
@racket[Var]; the check accepts a finite, fully resolved term when
@racket[make-predicate] accepts it for the annotated type. Types that
cannot be converted to a predicate are rejected by Typed Racket.
An unannotated binder or a binder annotated with the built-in
@racket[Any] adds no goal, so it can still have a symbolic answer.
These are answer checks, not static types for logic variables or
constraints propagated by unification. They do not add annotations
to @racket[fresh].
Since the check is appended, it cannot undo a committed choice made by
@racket[conda] or @racket[condu].

@mk-examples[
(run 1 ([q : Integer]) (conde [(== q 'no)] [(== q 42)]))
(run* (q) (== q '(1 2)))
(run* (q) (fresh (a b) (== q (list a b a))))
(run 0 (q) succeed)
]
}

@subsection[#:tag "typed-run-elaboration"]{How query annotations become goals}

For an annotation other than the built-in @racket[Any], the first form
behaves like the schematic expansion below it:

@racketblock[
 (run* ([x : T]) g)
 (let ([to (make-relation T)])
   (run* (x) g (to x)))
]

Here @tt{make-relation} is a private macro: @tt{(make-relation T)}
stands for @tt{(predicate->relation (make-predicate T))}.
@tt{make-predicate} builds a Typed Racket predicate.
@tt{predicate->relation} lifts that predicate to a relation: given a
term, the relation produces a goal that checks its fully resolved value.
Neither helper is part of the public API; the second form illustrates
the expansion, not a query to copy into a client module.

The relation is constructed outside the scope of the logic variable
@racket[x], so the query binder cannot shadow the type name in
@racket[T]. The goal @tt{(to x)} is appended after the user's goals and
runs before counting or reifying answers. For example, in
@racket[(run* ([x : Integer]) (== x 42))], @racket[(== x 42)] binds
@racket[x] before the integer check; checking the still-unbound variable
first would fail. Omitting the annotation or using the built-in
@racket[Any] does not generate a check.

@section[#:tag "trs1-goals"]{Goals}

@deftogether[(@defthing[succeed Goal]
              @defthing[fail Goal])]{
The goal that always succeeds once and the goal that never succeeds.
(Chapter 1.)

@mk-examples[
(run* (q) succeed)
(run* (q) fail)
]
}

@defproc[(== [u Term] [v Term]) Goal]{
Unifies @racket[u] with @racket[v] (see @racket[unify]).  The goal
succeeds once if they unify and fails otherwise.  Because
@racket[ext-s] performs the occurs check, a variable cannot be unified
with a term that properly contains it.  (Chapter 1; the occurs check is
discussed in Chapter 9.)

@mk-examples[
(run* (q) (fresh (x) (== q (cons x 2)) (== x 1)))
(run* (q) (== q (list q)))
]
}

@defform[(fresh (x ...) goal ...)]{
Binds each @racket[x] to a new variable and behaves as
@racket[(all goal ...)].  The variables are created when the resulting
goal is applied to a substitution, not when the @racket[fresh]
expression is evaluated.  (Chapter 1.)

@mk-examples[
(run* (q) (fresh (a d) (== (cons a d) q) (== a 'head)))
]
}

@deftogether[(@defform[(all goal ...)]
              @defform[(alli goal ...)])]{
Conjunction.  @racket[(all)] and @racket[(alli)] are
@racket[succeed]; with goals, the result succeeds for each way of
satisfying every goal in sequence.

@racket[all] explores the answers of the first goal one at a time: for
the first answer it exhausts the rest of the conjunction before moving
to the second answer.  @racket[alli] (``all, interleaved'') alternates
between the answers produced for different answers of the earlier
goals, so a later answer of the first goal is reached even when an
earlier one leads to infinitely many results.  (@racket[all],
Chapter 6; @racket[alli], Chapter 6.)

In the examples below, the first goal chooses @racket['L] or
@racket['R], and @racket[counto] then relates @racket[n] to a list of
@racket['I]s of any length.  The first choice already has infinitely
many answers, so @racket[all] never reaches @racket['R];
@racket[alli] alternates between the two choices.

@mk-examples[
(: counto (→ Term Goal))
(define (counto n)
  (conde
    [(== n '())]
    [(fresh (m) (== n (cons 'I m)) (counto m))]))
(run 6 (q)
  (fresh (n side)
    (all (conde [(== side 'L)] [(== side 'R)]) (counto n))
    (== q (cons side n))))
(run 6 (q)
  (fresh (n side)
    (alli (conde [(== side 'L)] [(== side 'R)]) (counto n))
    (== q (cons side n))))
]
}

@deftogether[(@defform[#:literals (else)
                       (conde clause ...)
                       #:grammar ([clause [goal ...+]
                                          [else goal ...]])]
              @defform[(condi clause ...)])]{
Disjunction.  Each @racket[clause] is a conjunction of goals; the
result succeeds for every answer of every clause.  An @racket[else]
clause, if present, must come last, and behaves like any other clause.
With no clauses the result is @racket[fail].

@racket[conde] is depth-first: it produces all the answers of the first
clause before any answer of the second, so a clause with infinitely
many answers hides every clause after it.  @racket[condi] (``cond,
interleaved'') alternates between the clauses.  (@racket[conde],
Chapter 1; @racket[condi], Chapter 6.)

@mk-examples[
(: repeato (→ Term Term Goal))
(define (repeato x l)
  (conde
    [(== l '())]
    [(fresh (d) (== l (cons x d)) (repeato x d))]))
(run 6 (q) (conde [(repeato 'a q)] [(repeato 'b q)]))
(run 6 (q) (condi [(repeato 'a q)] [(repeato 'b q)]))
]
}

@deftogether[(@defform[(conda clause ...)]
              @defform[(condu clause ...)])]{
Committed choice, with the same clause syntax as @racket[conde].  The
first goal of each clause acts as a test.  The first clause whose test
succeeds is chosen, and the remaining clauses are discarded.

In @racket[conda] (``soft cut''), every answer of the chosen test is
passed to the rest of its clause.  In @racket[condu] (``committed
choice''), only the first answer of the test is kept.  Neither form is
relational in general: the result can depend on how much is already
known about the variables.  (Chapter 10.)

@mk-examples[
(run* (q) (conda [(conde [(== q 1)] [(== q 2)])] [(== q 3)]))
(run* (q) (condu [(conde [(== q 1)] [(== q 2)])] [(== q 3)]))
(run* (q) (conda [fail] [(== q 3)]))
]
}

@section[#:tag "trs1-substitutions"]{Substitutions and Unification}

These are the operations of Chapter 9.

@deftogether[(@defthing[empty-s Substitution]
              @defproc[(size-s [s Substitution]) Index])]{
The empty substitution and the number of associations in a
substitution.
}

@defproc*[([(ext-s [x Var] [v Data] [s Substitution]) Substitution]
           [(ext-s [x Var] [v Term] [s Substitution]) (Option Substitution)])]{
Extends @racket[s] with the association of @racket[x] to @racket[v].
If @racket[v] is ground the extension always succeeds; otherwise
@racket[ext-s] returns @racket[#f] when @racket[x] occurs in
@racket[v] (after walking), which would make the substitution
circular.  The two cases are reflected in the type.

@mk-examples[
(define x (var 'x))
(ext-s x '(1 2) empty-s)
(ext-s x (list 1 x) empty-s)
]
}

@defproc[(occurs? [x Var] [v Term] [s Substitution]) Boolean]{
Determines whether @racket[x] appears in @racket[v] once every variable
in @racket[v] has been replaced through @racket[s].
}

@defproc[(walk [v Term] [s Substitution]) Term]{
If @racket[v] is a variable associated in @racket[s], follows the
chain of associations and returns the first term that is not an
associated variable; otherwise returns @racket[v].  Pairs are not
traversed.

@mk-examples[
(define x (var 'x))
(define y (var 'y))
(walk x (list (cons x y) (cons y 'end)))
(walk (cons x x) (list (cons x 1)))
]
}

@defproc[(walk* [v Term] [s Substitution]) Term]{
Like @racket[walk], but also walks inside pairs, so the result contains
only variables that @racket[s] leaves unassociated.

@mk-examples[
(define x (var 'x))
(walk* (cons x x) (list (cons x 1)))
]
}

@defproc[(unify [u Term] [v Term] [s Substitution]) (Option Substitution)]{
Returns a substitution that extends @racket[s] and makes @racket[u]
and @racket[v] equal, or @racket[#f] if there is none.  Variables are
compared with @racket[eq?], pairs are unified component by component,
and literals are compared with @racket[equal?].

@mk-examples[
(define x (var 'x))
(define y (var 'y))
(unify (cons x 2) (cons 1 y) empty-s)
(unify (cons x 2) (cons 1 3) empty-s)
]
}

@deftogether[(@defproc[(reify-name [n Index]) Symbol]
              @defproc[(reify-s [v Term] [s Substitution]) Substitution]
              @defproc[(reify [v Term]) Term])]{
Reification turns the unassociated variables in an answer into
readable symbols.  @racket[reify-name] produces the symbol for the
@racket[n]th variable, @racket[reify-s] extends @racket[s] by
associating each not-yet-associated variable in @racket[v] with the
next name, and @racket[reify] applies @racket[walk*] to @racket[v]
with the result of @racket[(reify-s v empty-s)].

@mk-examples[
(define x (var 'x))
(define y (var 'y))
(reify (list x y x))
]
}

@section[#:tag "trs1-streams"]{Streams}

The operators of the appendix ``Connecting the Wires'' are written
here with a few stream operations, which are the only code that knows
how @racket[Streamof] is represented: the book's @tt{mzero},
@tt{unit}, and @tt{choice} become @racket[empty-stream],
@racket[(stream a)], and @racket[(stream-cons a e)], and its
@racket[case∞] is defined with them.  A reader who wonders what
@racket[case∞] does with a stream can read it off its definition below.
Everything is exported so that goals can be written and examined at
the level of streams.

@subsection[#:tag "trs1-stream-constructors"]{Constructing Streams}

@deftogether[(@defthing[empty-stream Null]
              @defform[(stream a ...)]
              @defform[(stream-cons a d)])]{
@racket[empty-stream] is the empty stream @racket['()], the book's
@tt{mzero}.  @racket[(stream a ...)] is the stream of the answers
@racket[a ...]; @racket[(stream a)], the book's @tt{unit}, is known to
end after @racket[a].  @racket[(stream-cons a d)] is @racket[a]
followed by the stream @racket[d], which is evaluated only when the
rest is asked for; the book's @tt{(choice a f)} is
@racket[(stream-cons a (f))].
}

@subsection[#:tag "trs1-stream-observers"]{Reading Streams}

@deftogether[(@defproc[(stream-empty? [a∞ (Streamof a)]) Boolean]
              @defproc[(stream-singleton? [a∞ (Pair a (∪ Null (Suspension a)))]) Boolean]
              @defproc[(stream-first [a∞ (Pair a (∪ Null (Suspension a)))]) a]
              @defproc[(stream-rest [a∞ (Pair a (∪ Null (Suspension a)))])
                       (Streamof a)])]{
@racket[stream-empty?] recognizes @racket[empty-stream], and
@racket[stream-singleton?] a nonempty stream known to end after its
first answer, without forcing anything.  @racket[stream-first] returns
the first answer of a nonempty stream, which is always already
computed.  @racket[stream-rest] returns the rest:
@racket[empty-stream] after a single answer, and otherwise the stream
produced by calling the suspension.

@mk-examples[
(define a∞ (stream-cons 1 (begin (displayln "rest") (stream 2))))
(stream-first a∞)
(stream-singleton? a∞)
(stream-rest a∞)
(stream-singleton? (stream 2))
]
}

@subsection[#:tag "trs1-case-inf"]{Lambdas and @racket[case∞]}

@deftogether[(@defform[(λG (s) body ...+)]
              @defform[#:literals (:) (λF : a body ...+)])]{
@racket[λG] builds a @racket[Goal] whose substitution argument is
@racket[s].  @racket[λF] builds a thunk of type
@racket[(Suspension a)], used to suspend the rest of a stream.
}

@defform[#:id case∞
         (case∞ e
           [() on-zero]
           [(a) on-one]
           [(a f) on-choice])]{
Evaluates @racket[e] to a stream and dispatches on its shape, binding
the single answer, or the first answer and the suspended rest.  It is
defined as

@racketblock[
(let ([a∞ e])
  (cond
    [(stream-empty? a∞) on-zero]
    [(stream-singleton? a∞)
     (define a (stream-first a∞))
     on-one]
    [else
     (define a (stream-first a∞))
     (define (f) (stream-rest a∞))
     on-choice]))
]

so @racket[f] is a suspension that, when called, produces the rest of
the stream.  The single answer is told apart with
@racket[stream-singleton?] rather than by looking at
@racket[(stream-rest a∞)], because that would force the rest at once:
then a branch that never produces an answer could hold back the
answers before it.
}

@subsection[#:tag "trs1-appendix"]{The Operators of the Appendix}

@defproc[(map∞ [n (Option Integer)] [p (→ a b)] [a∞ (Streamof a)])
         (Listof b)]{
Applies @racket[p] to the first @racket[n] answers of @racket[a∞]
(all of them when @racket[n] is @racket[#f]), forcing only as much of
the stream as needed.  This is what @racket[run] uses.

@mk-examples[
(map∞ #f size-s
      ((conde [succeed] [(fresh (x) (== x 1))]) empty-s))
]
}

@deftogether[(@defproc[(mplus [a∞ (Streamof a)] [f (Suspension a)])
                       (Streamof a)]
              @defproc[(bind [a∞ (Streamof a)] [g (→ a (Streamof a))])
                       (Streamof a)])]{
@racket[mplus] appends the stream produced by @racket[f] after
@racket[a∞]; @racket[bind] applies @racket[g] to every answer of
@racket[a∞] and combines the results with @racket[mplus].  Together
with @racket[stream] and @racket[empty-stream] they form the stream monad on
which @racket[conde] and @racket[all] are built.
}

@deftogether[(@defproc[(mplusi [a∞ (Streamof a)] [f (Suspension a)])
                       (Streamof a)]
              @defproc[(bindi [a∞ (Streamof a)] [g (→ a (Streamof a))])
                       (Streamof a)])]{
Interleaving versions of @racket[mplus] and @racket[bind]: after each
answer, @racket[mplusi] swaps the roles of its two streams.  They
underlie @racket[condi] and @racket[alli].
}

@deftogether[(@defform[(ife g0 g1 g2)]
              @defform[(ifi g0 g1 g2)]
              @defform[(ifa g0 g1 g2)]
              @defform[(ifu g0 g1 g2)])]{
Two-way choices from which the @racket[cond] forms are built:
@racket[(cond-aux ifer clause ...)] turns each clause into
@racket[(ifer test (all goal ...) rest)].  @racket[ife] and
@racket[ifi] behave like @racket[(conde [g0 g1] [g2])] and
@racket[(condi [g0 g1] [g2])].  @racket[ifa] and @racket[ifu] run
@racket[g2] only when @racket[g0] has no answer; otherwise they pass
all answers (@racket[ifa]) or the first answer (@racket[ifu]) of
@racket[g0] to @racket[g1].
}

@deftogether[(@defform[(cond-aux ifer clause ...)]
              @defform[(all-aux bnd goal ...)])]{
The macros that generate the @racket[cond] forms from an
@racket[if]-form and the conjunctions from a binding operator
(@racket[bind] or @racket[bindi]).
}
