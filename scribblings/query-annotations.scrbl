#lang scribble/manual

@(require (for-label typed/racket/base))

@title[#:tag "typed-run-elaboration"]{How query annotations become goals}

All three editions support optional type annotations in the binder lists
of @racket[run] and @racket[run*]. Their query syntax and answer shapes
are documented separately: @secref["microKanren-running"],
@secref["trs1-interface"] in the first edition, and
@secref["trs2-interface"] in the second edition.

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
