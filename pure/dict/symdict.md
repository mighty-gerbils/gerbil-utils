# Persistent symbol dictionaries

```scheme
(import :clan/pure/dict/symdict)
```

Keys must be symbols. Iteration follows the underlying symbol hash order.

## Construction

```scheme
empty-symdict
(symdict (key value) ...)
(symdict? x) => :boolean
(symdict-empty? d) => :boolean
```

Start with the empty dictionary or construct one from key/value forms.

## Lookup

```scheme
(symdict-ref d key) => :t
(symdict-ref d key (fallback : :procedure)) => :t
(symdict-get d key (default #f)) => :t
(symdict-has-key? d key) => :boolean
```

For a missing key, `ref` calls its fallback thunk or raises an error when omitted.
`get` takes a fallback value. Membership distinguishes a stored false value from
absence.

## Updates

```scheme
(symdict-put d key value) => symdict
(symdict-update d key (f : :procedure) initial) => symdict
(symdict-remove d key) => symdict
```

Return a dictionary with one entry inserted, transformed or removed. Update
applies the procedure to the old value or, for a missing key, to the supplied
initial value.

```scheme
(def d (symdict ('count 10)))
(symdict-ref (symdict-update d 'count 1+ 0) 'count) ;; => 11
(symdict-ref d 'count)                              ;; => 10
```

## Association lists

```scheme
(list->symdict (entries : :list)) => symdict
(symdict-put/list d (entries : :list)) => symdict
(symdict->list d) => :list
(symdict-keys d) => :list
(symdict-values d) => :list
```

Each input entry is a pair. Later entries for an equal key supersede earlier
entries. Keys and values traverse in corresponding order.

## Equality

```scheme
(symdict=? a b (value=? : :procedure := equal?)) => :boolean
```

Compares key membership and corresponding values. Dictionary construction order
does not affect equality.

## Representation

```scheme
(symdict->repr-sexpr value-converter) => :procedure
(repr-sexpr->symdict value-converter) => :procedure
```

The returned procedures encode and decode a dictionary, applying the supplied
conversions to values and preserving symbol keys as quoted data. The outer tag is
`symdict`.
