# Mutable AVL maps

```scheme
(import :clan/stateful-avl-map)
```

Store keys and values in a balanced binary search tree. A key comparer returns −1,
0, or 1, and the same ordering must be used throughout the tree’s lifetime.

## Construction and updates

```scheme
(make-empty-avl-map) => avl-map
(avl-map-singleton key value) => avl-map
(avl-map-empty? node) => :boolean
(avl-map-put! comparer node key value)
(avl-map-remove! comparer node key (default #f))
```

The root remains usable as the map is updated and rebalanced.

## Lookup

```scheme
(avl-map-lookup comparer node key) => (values :t :boolean)
(avl-map-ref comparer node key) => :t
(avl-map-ref comparer node key default) => :t
(avl-map-get comparer node key) => :t
(avl-map-key? comparer node key) => :boolean
```

Lookup returns the stored value and a presence flag. The flag distinguishes a
missing key from a stored false. Ref uses its supplied fallback or raises for a
missing key. Get defaults to false.

```scheme
(def m (avl-map-singleton 7 #f))
(def (compare a b) (cond ((< a b) -1) ((> a b) 1) (else 0)))
(call-with-values (lambda () (avl-map-lookup compare m 7)) list) ;; => (#f #t)
```

## Ordered traversal

```scheme
(avl-map-for-each! map f)
(avl-map-for-each-in-reverse! map f)
(avl-map-size map) => :integer
(alist<-avl-map map) => :list
(avl-map<-alist comparer entries) => avl-map
(table<-avl-map map) => HashTable
(avl-map<-table comparer table) => avl-map
```

Visit key/value entries in increasing or decreasing order, count them, or convert
between maps, association lists and hash tables.
