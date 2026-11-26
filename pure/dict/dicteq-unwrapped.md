# Unwrapped dicteq dictionaries

```scheme
(import :clan/pure/dict/dicteq-unwrapped)
```

This module exposes the backing representation of [the wrapped
dictionary](dicteq.md) as a tree of identity-hash buckets. Keep values from one
representation together.

## Operations

```scheme
empty-dicteq
(dicteq-empty? d) => :boolean
(dicteq-ref d key) => :t
(dicteq-ref d key (fallback : :procedure)) => :t
(dicteq-get d key (default #f)) => :t
(dicteq-has-key? d key) => :boolean
(dicteq-put d key value) => RBTree
(dicteq-update d key (f : :procedure) initial) => RBTree
(dicteq-remove d key) => RBTree
(dicteq-keys d) => :list
(dicteq-values d) => :list
(dicteq-put/list d entries) => RBTree
(list->dicteq entries) => RBTree
(dicteq->list d) => :list
(dicteq=? a b (value=? : :procedure := equal?)) => :boolean
```

Lookup, persistent updates, traversal, and conversion follow the wrapped
procedures linked above. To construct an unwrapped dictionary use the empty
constant or the association-list constructor.
