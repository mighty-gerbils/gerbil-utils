# Unwrapped symdict dictionaries

```scheme
(import :clan/pure/dict/symdict-unwrapped)
```

This module exposes the backing representation of [the wrapped
dictionary](symdict.md) as a red-black tree ordered by symbol hash. Keep values
from one representation together.

## Operations

```scheme
empty-symdict
(symdict-empty? d) => :boolean
(symdict-ref d key) => :t
(symdict-ref d key (fallback : :procedure)) => :t
(symdict-get d key (default #f)) => :t
(symdict-has-key? d key) => :boolean
(symdict-put d key value) => RBTree
(symdict-update d key (f : :procedure) initial) => RBTree
(symdict-remove d key) => RBTree
(symdict-keys d) => :list
(symdict-values d) => :list
(symdict-put/list d entries) => RBTree
(list->symdict entries) => RBTree
(symdict->list d) => :list
(symdict=? a b (value=? : :procedure := equal?)) => :boolean
```

Lookup, persistent updates, traversal, and conversion follow the wrapped
procedures linked above. To construct an unwrapped dictionary use the empty
constant or the association-list constructor.
