# Optional values

```scheme
(import :clan/option)
```

Use `(some value)` for presence and `#f` for absence. This module uses the
lowercase `some` structure. Every Scheme value, including `#f` and void, can be a
payload.

## some

```scheme
(some value) => some
(make-some value) => some
(some? x) => :boolean
(some-value (x : some)) => :t
some::t
```

Construct, recognize and access a transparent one-field structure. Use `(some v)`
as a match pattern to bind its payload.

## option?

```scheme
(option? x) => :boolean
```

Recognizes either a `some` or `#f`. The accessors and combinators below also
accept other markers for absence.

## Accessors

```scheme
(option-ref x) => :t
(option-get x (default #f)) => :t
(option-get/default x (default : :procedure := false)) => :t
```

Each returns the payload when present. On absence, `option-ref` raises an error,
`option-get` returns the fallback value and `option-get/default` calls its
fallback thunk.

```scheme
(option-get (some #f) 42) ;; => #f
```

## map/option and bind/option

```scheme
(map/option (f : :procedure) x) => :t
(bind/option x (f : :procedure)) => :t
```

On presence, map wraps the callback result in `some` and bind returns it directly.
Both pass an absence marker through unchanged.

```scheme
(map/option not (some #t)) ;; => (some #f)
```

## for-each/option

```scheme
(for-each/option (f : :procedure) x) => :t
```

Calls `f` on a present payload and wraps the result in `some`. On absence it
returns void.

## Lists

```scheme
(list<-option x) => :list
(list-map/option (f : :procedure) (items : :list)) => :t
```

The conversion returns the singleton payload list or the empty list. List mapping
collects payloads in input order into a single `some`. It returns immediately on
the first non-`some` result, passing that result through.

```scheme
(list-map/option make-some [1 #f]) ;; => (some (1 #f))
```
