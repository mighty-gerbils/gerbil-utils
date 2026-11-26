# Persistent identity dictionaries

```scheme
(import :clan/pure/dict/dicteq)
```

Uses `eq?` for keys. Distinct objects can be distinct keys even when their
contents are equal.

## Construction

```scheme
empty-dicteq
(dicteq (key value) ...)
(dicteq? x) => :boolean
(dicteq-empty? d) => :boolean
```

Start with the empty dictionary or construct one from key/value forms.

## Lookup

```scheme
(dicteq-ref d key) => :t
(dicteq-ref d key (fallback : :procedure)) => :t
(dicteq-get d key (default #f)) => :t
(dicteq-has-key? d key) => :boolean
```

For a missing key, `ref` calls its fallback thunk or raises an error when omitted.
`get` takes a fallback value. Membership distinguishes a stored false value from
absence.

```scheme
(def key (list 'a))
(def d (dicteq (key 10)))
(dicteq-get d key)       ;; => 10
(dicteq-get d (list 'a)) ;; => #f
```

## Updates

```scheme
(dicteq-put d key value) => dicteq
(dicteq-update d key (f : :procedure) initial) => dicteq
(dicteq-remove d key) => dicteq
```

Return a dictionary with one entry inserted, transformed or removed. Update
applies the procedure to the old value or, for a missing key, to the supplied
initial value.

## Association lists

```scheme
(list->dicteq (entries : :list)) => dicteq
(dicteq-put/list d (entries : :list)) => dicteq
(dicteq->list d) => :list
(dicteq-keys d) => :list
(dicteq-values d) => :list
```

Each input entry is a pair. Later entries for an equal key supersede earlier
entries. Keys and values traverse in corresponding order.

## Equality

```scheme
(dicteq=? a b (value=? : :procedure := equal?)) => :boolean
```

Compares key membership and corresponding values. Dictionary construction order
does not affect equality.

## Representation

```scheme
(dicteq->repr-sexpr key-converter value-converter) => :procedure
(repr-sexpr->dicteq key-converter value-converter) => :procedure
```

The returned procedures encode and decode a dictionary, applying the supplied
conversions to each key and value. The outer tag is `dicteq`.
