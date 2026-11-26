# List utilities and C3 precedence

```scheme
(import :clan/list)
```

Search, transform and deduplicate lists, or linearize a hierarchy with ordered
direct parents.

## Searching

```scheme
(find-tail pred lst) => (Maybe :list)
(list-index pred lst . lists) => (Maybe :fixnum)
(index-of lst element) => (Maybe :fixnum)
(extremum<-list pred lst (empty-case #f)) => :t
```

Return the first matching tail, position, equal element’s position, or extremal
element respectively. Multi-list index searches stop at the shortest input.

## C3 linearization

```scheme
(c3-compute-precedence-list x get-supers: get-supers get-name: (get-name identity)
                            get-precedence-list: (precedence (get-precedence-list<-get-supers get-supers))) => :list
(get-precedence-list<-get-supers get-supers) => :procedure
```

Provide an ordered list of direct supers for each node. The result starts with the
node and respects local precedence and inherited order. Inconsistent parent
constraints raise an error.

## Deduplication

```scheme
(remove-duplicates l test: (test equal?) key: (key identity) from-end?: (from-end? #f)) => :list
(pushnew! element place)
(pushnew! element place test)
```

By default the last occurrence of a key survives. Pass `from-end?: #t` to keep the
first occurrence. `pushnew!` prepends an element only if it is absent.

```scheme
(remove-duplicates '(a b a))               ;; => (b a)
(remove-duplicates '(a b a) from-end?: #t) ;; => (a b)
```

## Traversal and construction

```scheme
(list-map items f) => :list
(merge-lists . lists) => :list
(pair-tree-for-each! tree f)
(flatten-pair-tree tree) => :list
(remove-nulls lists) => :list
(alist<-fun-list f items) => :list
(alist<-hash-list table keys) => :list
```

Merge interleaves lists until each is exhausted. Pair-tree traversal visits leaves
in car-before-cdr order and skips empty lists. The alist helpers associate each
item with its computed value or hash lookup.
