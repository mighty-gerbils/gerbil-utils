# Persistent dictionaries with rational keys

```scheme
(import :clan/pure/dict/rationaldict)
```

Keys are ordered numerically. Updates return a new dictionary while earlier
versions remain available.

## Construction

```scheme
empty-rationaldict
(rationaldict (key value) ...)
(rationaldict? obj) => :boolean
(rationaldict-empty? d) => :boolean
```

Construct a dictionary from key/value forms. Later entries replace earlier values
for equal keys.

## Lookup

```scheme
(rationaldict-has-key? d key) => :boolean
(rationaldict-get d key (default #f)) => :t
(rationaldict-ref d key) => :t
(rationaldict-ref d key (fallback : :procedure)) => :t
```

A present key returns its stored value, including false. For a missing key, `get`
returns the fallback value and `ref` invokes the optional fallback thunk or raises
an error.

## Updates

```scheme
(rationaldict-put d key value) => rationaldict
(rationaldict-update d key (f : :procedure) initial) => rationaldict
(rationaldict-remove d key) => rationaldict
```

Insert or replace an entry, transform a value, or remove a key. For a missing key,
update stores `(f initial)`.

## Traversal and conversion

```scheme
(rationaldict-keys d) => :list
(rationaldict-values d) => :list
(rationaldict->list d) => :list
(list->rationaldict (entries : :list)) => rationaldict
(rationaldict-put/list d (entries : :list)) => rationaldict
```

Traverse in ascending key order. List conversion uses `(key . value)` pairs.

```scheme
(rationaldict-keys (rationaldict (2/3 'a) (1/2 'b))) ;; => (1/2 2/3)
```

## Extrema and equality

```scheme
(rationaldict-min-key d (default #f)) => :t
(rationaldict-max-key d (default #f)) => :t
(rationaldict=? a b (value=? : :procedure := equal?)) => :boolean
```

The extrema return the fallback for an empty dictionary. Equality requires the
same keys and pairwise equal values under `value=?`.

## Representation

```scheme
(rationaldict->repr-sexpr (encode : :procedure)) => :procedure
(repr-sexpr->rationaldict (decode : :procedure)) => :procedure
```

The first result converts a dictionary into `(rationaldict (key encoded-value)
...)`. The inverse accepts that shape and decodes each value.
