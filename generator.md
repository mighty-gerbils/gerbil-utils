# Single-pass generators

```scheme
(import :clan/generator)
```

A generating procedure supplies successive values. At exhaustion it calls its
end-of-input callback, which by default raises the EOF object.

## Sources and sinks

```scheme
(generating<-list items) => :procedure
(list<-generating g) => :list
(generating<-vector v start: (start 0) end: (end #f)) => :procedure
(generating-reverse<-vector v start: (start 0) end: (end #f)) => :procedure
(vector<-generating g) => :vector
(generating<-for-each producer) => :procedure
(generating-for-each! g visit)
```

List and vector adapters preserve element order unless reverse traversal is
requested. A push producer takes a callback and invokes it for each item.
Collecting from a generator consumes it.

## Transforming and collecting

```scheme
(generating-map g f) => :procedure
(generating-filter pred g) => :procedure
(generating-fold g seed f) => :t
(generating-take g n (short-ok? #f)) => :list
(generating-count g) => :integer
(generating-drop-until g pred) => :t
```

Fold calls `(f item accumulator)`. Take requires N items unless a short result is
allowed. Drop consumes and returns the first matching item.

```scheme
(list<-generating (generating-filter odd? (generating<-list [1 2 3]))) ;; => (1 3)
```

## Combining generators

```scheme
(generating-partition g pred) => (values :procedure :procedure)
(generating-flatten generators) => :procedure
(generating-merge generators merge: (merge identity) priority: (priority identity)
                  priority=: (priority= equal?) priority<: (priority< <)) => :procedure
```

Partition buffers items for the other output when the two are consumed unevenly.
Flatten concatenates successive streams. Merge expects ordered streams and passes
a generator of equal-priority values to the merge callback.

## Iterator adapters

```scheme
(in-cothread (producer : :procedure)) => Iterator
(generating<-iter iterator) => :procedure
(iter-for-each! iterator f)
```

A cothread producer calls `yield` with each value. Gerbil iterators signal
exhaustion with the EOF object.
