# Persistent dictionaries

```scheme
(import :clan/pure/dict)
```

This module re-exports four persistent dictionary APIs. Each update returns a
dictionary and preserves the previous version.

## Choosing a representation

```scheme
(list->assq entries) => :list
(list->dicteq entries) => dicteq
(list->rationaldict entries) => rationaldict
(list->symdict entries) => symdict
```

Use [assq](dict/assq.md) for a small association list, [dicteq](dict/dicteq.md)
for identity keys, [rationaldict](dict/rationaldict.md) for numeric ordering, and
[symdict](dict/symdict.md) for symbol keys. Each constructor accepts a list of
key/value pairs.
