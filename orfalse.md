# Optional values represented by false

```scheme
(import :clan/orfalse)
```

Here `#f` means absent. Every other value, including zero and the empty list, is
present. Use `:clan/option` to carry a present `#f`.

## Conversions

```scheme
(Option<-OrFalse x) => (Maybe some)
(Maybe<-OrFalse x) => :t
(list<-orfalse x) => :list
```

For a present value, the results are `(some x)`, `x`, and `[x]`. For absence they
are `#f`, `(void)`, and `[]`. Converting a present void value to the `:clan/maybe`
representation loses that distinction.

## Accessors

```scheme
(orfalse-ref x) => :t
(orfalse-get x (default #f)) => :t
(orfalse-get/default x (default : :procedure := false)) => :t
```

Each accessor returns a present value directly. On absence, `orfalse-ref` raises
an error, `orfalse-get` returns the fallback value, and `orfalse-get/default`
calls its zero-argument fallback.

## Mapping and binding

```scheme
(map/orfalse (f : :procedure) x) => :t
(bind/orfalse x (f : :procedure)) => :t
(for-each/orfalse (f : :procedure) x)
```

All three skip the callback for `#f`. Map and bind return `#f` in that case, or
the result of `(f x)` for a present value. Use `for-each/orfalse` for side
effects.

## list-map/orfalse

```scheme
(list-map/orfalse (f : :procedure) (items : :list)) => (Maybe :list)
```

Calls `f` from left to right and collects its results. The first false result
stops traversal and returns `#f`. Empty input produces `[]`.

```scheme
(list-map/orfalse string->number ["0" "4"]) ;; => (0 4)
```
