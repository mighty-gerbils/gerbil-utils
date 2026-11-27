# Optional values represented by void

```scheme
(import :clan/orvoid)
```

In this module `(void)` represents absence. A false value is present.

## Conversions

```scheme
(Option<-OrVoid x) => (Maybe Some)
(OrVoid<-Option x) => :t
(Maybe<-OrVoid x) => (Maybe :t)
(list<-orvoid x) => :list
```

Convert to or from the `Some` wrapper of `:std/struct/option`. A present void
payload becomes indistinguishable from absence in the orvoid representation.
`list<-orvoid` returns zero or one element.

```scheme
(list<-orvoid #f) ;; => (#f)
```

## Accessors

```scheme
(orvoid-ref x) => :t
(orvoid-get x (default #f)) => :t
(orvoid-get/default x (default : :procedure := false)) => :t
```

On absence, respectively raise an error, return the fallback value, or call the
fallback thunk. Otherwise return the supplied value.

## Callbacks

```scheme
(map/orvoid (f : :procedure) x) => :t
(bind/orvoid x (f : :procedure)) => :t
(for-each/orvoid (f : :procedure) x)
```

All three skip absent values. Map and bind return void for absence and the
callback result for presence. Use `for-each/orvoid` for effects.

## list-map/orvoid

```scheme
(list-map/orvoid (f : :procedure) (items : :list)) => :t
```

Collects results in input order. The first void result stops traversal and returns
void. Empty input yields an empty list.
