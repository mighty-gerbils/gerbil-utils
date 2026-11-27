# Optional values represented by false

```scheme
(import :clan/maybe)
```

Here `#f` means absent. Every other value, including zero and the empty list, is
present. Use `(Some x)` from `:std/struct/option` to carry a present `#f`.
This is the convention of the `(Maybe T)` type annotation of the Gerbil v0.19 prelude.

## Conversions

```scheme
(Option<-Maybe x) => (Maybe Some)
(Maybe<-Option x) => (Maybe :t)
(OrVoid<-Maybe x) => :t
(list<-maybe x) => :list
```

For a present value, the results are `(Some x)`, `x`, and `[x]`. For absence they
are `#f`, `(void)`, and `[]`. Converting a present void value to the `:clan/orvoid`
representation loses that distinction.

## Accessors

```scheme
(maybe-ref x) => :t
(maybe-get x (default #f)) => :t
(maybe-get/default x (default : :procedure := false)) => :t
```

Each accessor returns a present value directly. On absence, `maybe-ref` raises
an error, `maybe-get` returns the fallback value, and `maybe-get/default`
calls its zero-argument fallback.

## Mapping and binding

```scheme
(map/maybe (f : :procedure) x) => :t
(bind/maybe x (f : :procedure)) => :t
(for-each/maybe (f : :procedure) x)
```

All three skip the callback for `#f`. Map and bind return `#f` in that case, or
the result of `(f x)` for a present value. Use `for-each/maybe` for side
effects.

## list-map/maybe

```scheme
(list-map/maybe (f : :procedure) (items : :list)) => (Maybe :list)
```

Calls `f` from left to right and collects its results. The first false result
stops traversal and returns `#f`. Empty input produces `[]`.

```scheme
(list-map/maybe string->number ["0" "4"]) ;; => (0 4)
```
