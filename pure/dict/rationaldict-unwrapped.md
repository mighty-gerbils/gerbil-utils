# Unwrapped rationaldict dictionaries

```scheme
(import :clan/pure/dict/rationaldict-unwrapped)
```

This module exposes the backing representation of [the wrapped
dictionary](rationaldict.md) as a red-black tree ordered by rational key. Keep
values from one representation together.

## Operations

```scheme
empty-rationaldict
(rationaldict-empty? d) => :boolean
(rationaldict-ref d key) => :t
(rationaldict-ref d key (fallback : :procedure)) => :t
(rationaldict-get d key (default #f)) => :t
(rationaldict-has-key? d key) => :boolean
(rationaldict-put d key value) => RBTree
(rationaldict-update d key (f : :procedure) initial) => RBTree
(rationaldict-remove d key) => RBTree
(rationaldict-keys d) => :list
(rationaldict-values d) => :list
(rationaldict-put/list d entries) => RBTree
(list->rationaldict entries) => RBTree
(rationaldict->list d) => :list
(rationaldict=? a b (value=? : :procedure := equal?)) => :boolean
(rationaldict-min-key d (default #f)) => :t
(rationaldict-max-key d (default #f)) => :t
```

Lookup, persistent updates, traversal, and conversion follow the wrapped
procedures linked above. To construct an unwrapped dictionary use the empty
constant or the association-list constructor.
