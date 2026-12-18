# `typed/miniKanren/trs2/checked` (Experimental)

Opt-in boundary-checked query forms (`run/checked` and `run*/checked`) for TRS2
miniKanren, implemented without modifying `miniKanren/trs2/main.rkt` or any
other edition.

## Usage

```racket
#lang typed/racket/base

(require typed/miniKanren/trs2
         typed/miniKanren/trs2/checked)

;; Bare single binder -> (Listof Integer)
(run*/checked [x : Integer]
  (conde
    [(== x 'apple)]
    [(== x 42)]))
;; => '(42)

;; Single-binder list form -> (Listof (List Integer))
(run/checked 1 ([x : Integer])
  (conde
    [(== x 'apple)]
    [(== x 42)]))
;; => '((42))

;; Multi-binder list form -> (Listof (List Integer String))
(run*/checked ([x : Integer] [y : String])
  (== x 1)
  (== y "one"))
;; => '((1 "one"))
```

## Semantics

- **Opt-in boundary checking only.** Each binder introduces an ordinary `Var`
  inside the goal body, just like `run` / `fresh`. Candidate substitutions are
  checked at the query boundary after `walk`ing each query variable—before
  `reify`—so genuine ground symbols such as `'_0` are accepted for `Symbol`
  while unbound variables are rejected.
- **Whitelisted scalar domains with real Typed Racket narrowing.** Only ground
  scalar values matching a whitelisted type are accepted, narrowed via the
  corresponding Typed Racket predicate (no `cast` or unsafe operations):
  `Boolean`, `Number`, `Real`, `Integer`, `Natural`, `Positive-Integer`,
  `Exact-Positive-Integer`, `Flonum`, `Char`, `Bytes`, `String`, `Keyword`,
  `Null`, and `Symbol`. Unsupported types (e.g., pairs, lists, unions, `Var`,
  `Term`, `Any`) are rejected at compile time.
- **Exact answer shapes.** Bare `[x : T]` returns `(Listof T)`; `([x : T])`
  returns `(Listof (List T))`; `([x0 : T0] [x1 : T1] ...)` returns
  `(Listof (List T0 T1 ...))`. `#f` is a valid `Boolean` answer, not a failure
  sentinel.
- **Stream & limit behavior.** Filtering happens before counting, so rejected
  answers do not consume the `n`-answer budget. `n = 0` returns `'()` without
  starting the search, and the tail after the last accepted answer is not
  forced. Relative stream order is preserved.

## Explicit Non-Goals & Limitations

- **Not search-time type constraints.** Type annotations are not propagated
  during unification or stored in substitutions. In particular, committed choice
  (`conda` / `condu`) does not backtrack when a committed branch is later
  rejected at the boundary:

  ```racket
  (run*/checked [x : Integer]
    (conda
      [(== x 'apple)]
      [(== x 42)]))
  ;; => '()
  ```

- **No symbolic / residual answers.** Unbound variables and unbound aliases
  (including compatible ones such as `([x : Integer] [y : Integer]) (== x y)`)
  are rejected rather than returned as `(U T Var)`.
- **No termination or enumeration guarantees.** An infinite stream of rejected
  answers may diverge, and annotating a binder with `Integer` does not
  enumerate integers.

See [issue #21](https://github.com/NoahStoryM/miniKanren-typed/issues/21) for
the design discussion.
