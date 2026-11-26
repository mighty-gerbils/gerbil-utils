# Hash table utilities

```scheme
(import :clan/hash)
```

Count, filter and remove entries in mutable hash tables.

## Counting and summing

```scheme
(count-hash<-vector (from : :vector) start: (start 0)
                    end: (end (vector-length from)) to: (to (make-hash-table))) => HashTable
(sum<-hash-values (table : HashTable)) => :number
```

Adds one to the count for each element of the half-open slice and returns the
destination table. Existing counts are retained. `sum<-hash-values` adds the
numeric values, starting at zero.

```scheme
(def counts (count-hash<-vector '#(x y x)))
(hash-ref counts 'x)       ;; => 2
(sum<-hash-values counts)  ;; => 3
```

## Keys and sets

```scheme
(hash-keys/sort (table : HashTable) (pred : :procedure)) => :list
(hashset<-list (items : :list) (test equal?)) => HashTable
```

Sort keys using the supplied strict predicate. A set made from a list maps each
distinct element to `#t`.

## Choosing key equality

```scheme
(hash-table<-test (test : :procedure)) => HashTable
(specify-hash-table spec)
```

The procedure accepts `equal?`, `eqv?`, or `eq?`. The macro accepts those literal
identifiers, `()` for the default table, or an expression yielding a table.

## Removing entries

```scheme
(hash-removed (table : HashTable) key (default : :procedure := false)) => :t
```

Removes a present key and returns its former value, even when that value is false.
A missing key calls the fallback thunk.

## Filtering in place

```scheme
(hash-filter! (table : HashTable) (pred : :procedure))
(hash-filter-keys! (table : HashTable) (pred : :procedure))
(hash-restrict-keys! (table : HashTable) (keys : :list))
```

Keep entries satisfying `(pred key value)`, entries satisfying `(pred key)`, or
keys in the supplied list, respectively.
