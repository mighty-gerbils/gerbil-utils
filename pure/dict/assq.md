# Persistent association-list dictionaries

```scheme
(import :clan/pure/dict/assq)
```

The dictionary is a list of `(key . value)` pairs with unique keys compared by `eq?`.

## Lookup

```scheme
(assq-ref d key) => :t
(assq-ref d key (fallback : :procedure)) => :t
(assq-get d key (default #f)) => :t
(assq-has-key? d key) => :boolean
```

For a missing key, `ref` calls its fallback thunk or raises an error when omitted.
`get` takes a fallback value. Membership distinguishes a stored false value from
absence.

## Updates

```scheme
(assq-put d key value) => :list
(assq-update d key (f : :procedure) initial) => :list
(assq-remove d key) => :list
```

Return a dictionary with one entry inserted, transformed or removed. Update
applies the procedure to the old value or, for a missing key, to the supplied
initial value.

```scheme
(assq-put '((a . 1) (b . 2)) 'b 3) ;; => ((b . 3) (a . 1))
```

## Association lists

```scheme
(list->assq (entries : :list)) => :list
(assq-put/list d (entries : :list)) => :list
(assq-keys d) => :list
(assq-values d) => :list
```

Each input entry is a pair. Later entries for an equal key supersede earlier
entries. Keys and values traverse in corresponding order.

## Equality

```scheme
(assq=? a b (value=? : :procedure := equal?)) => :boolean
```

Compares key membership and corresponding values. Dictionary construction order
does not affect equality.

## Representation

```scheme
(assq->repr-sexpr key-converter value-converter) => :procedure
(repr-sexpr->assq key-converter value-converter) => :procedure
```

The returned procedures encode and decode a dictionary, applying the supplied
conversions to each key and value. The outer tag is `@list`.
