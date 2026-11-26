# Optional values represented by void

```scheme
(import :clan/maybe)
```

In this module `(void)` represents absence. A false value is present.

## Conversions

```scheme
(Option<-Maybe x) => (Maybe some)
(Maybe<-Option x) => :t
(list<-maybe x) => :list
```

Convert to or from the lowercase `some` wrapper of `:clan/option`. A present void
payload becomes indistinguishable from absence in the maybe representation.
`list<-maybe` returns zero or one element.

```scheme
(list<-maybe #f) ;; => (#f)
```

## Accessors

```scheme
(maybe-ref x) => :t
(maybe-get x (default #f)) => :t
(maybe-get/default x (default : :procedure := false)) => :t
```

On absence, respectively raise an error, return the fallback value, or call the
fallback thunk. Otherwise return the supplied value.

## Callbacks

```scheme
(map/maybe (f : :procedure) x) => :t
(bind/maybe x (f : :procedure)) => :t
(for-each/maybe (f : :procedure) x)
```

All three skip absent values. Map and bind return void for absence and the
callback result for presence. Use `for-each/maybe` for effects.

## list-map/maybe

```scheme
(list-map/maybe (f : :procedure) (items : :list)) => :t
```

Collects results in input order. The first void result stops traversal and returns
void. Empty input yields an empty list.
