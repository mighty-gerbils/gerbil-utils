# Functional and syntactic utilities

```scheme
(import :clan/base)
```

Core combinators used throughout the clan libraries.

## Composition and pipelines

```scheme
(compose . functions) => :procedure
(rcompose . functions) => :procedure
(!> x . functions) => :t
(!!> args . functions) => :t
(iterate-function n f . args) => :t
(iterated-function n f) => :procedure
```

Compose runs right to left, rcompose left to right. Each stage accepts all values
from the preceding stage. Start a pipeline with one argument using `!>` or with an
argument list using `!!>`.

```scheme
(!!> [3 4] + number->string) ;; => "7"
```

## Partial application

```scheme
(funcall f . args) => :t
(curry f . initial-args) => :procedure
(rcurry f . final-args) => :procedure
(constantly . results) => :procedure
(ensure-function x) => :procedure
```

Bind leading or trailing arguments, create a procedure returning fixed values, or
coerce a function designator into a procedure.

## Control and matching

```scheme
(nest outer ... inner)
(left-to-right f arg ...)
(let-match (pattern expr) body ...)
(when-match expr pattern body ...)
(lambda-match clause ...)
(ematch expr clause ...)
```

Nest appends each following form inside its predecessor. Left-to-right evaluates
operand expressions in source order. Matching helpers bind a pattern,
conditionally run a body, or create a one-argument matcher. `ematch` raises if no
clause applies.

## Updating places

```scheme
(shift! place ...)
(rotate! place ...)
(modify! place f ...)
(defonce (name) expr)
```

Shift assigns successive places leftward. Rotate moves the original first value to
the final place. Modify applies functions in order and stores the result.
`defonce` gives a thunk a delayed, memoized result.
