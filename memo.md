# Memoization

```scheme
(import :clan/memo)
```

Cache procedure results by normalized argument lists. Cached calls preserve
multiple return values.

## memoizing

```scheme
(memoizing (function : :procedure) table: (table #f) normalization: (normalization #f)
           call: (call #f) mutex: (mutex #t)) => :procedure
```

The default cache is a fresh equal-keyed hash table. Normalization receives the
supplied arguments and returns the cache key passed to `call`, which defaults to
`apply`. By default a fresh mutex protects both lookup and computation. Supply
`#f` for single-threaded access or pass a shared mutex with a shared table.

## define-memo-function

```scheme
(define-memo-function (name . formals) body ...)
(define-memo-function ((name option ...) . formals) body ...)
```

Defines a named memoized procedure. The second form supplies keywords to `memoizing`.

```scheme
(define-memo-function (divmod n d) (values (quotient n d) (remainder n d)))
(call-with-values (lambda () (divmod 17 5)) list) ;; => (3 2)
```

## Shared cache

```scheme
(memoized-funcall function arg ...) => :t
(memoized-apply function arg ... args) => :t
global-memoization-table
global-memoization-mutex
```

Caches calls in the module-wide table, retaining both the function and its
arguments. The apply form takes a final list of arguments.
