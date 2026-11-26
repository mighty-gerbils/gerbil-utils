# Sorting lists and vectors

```scheme
(import :clan/sort)
```

All four procedures take a sequence followed by a strict element comparator. The
result has the same sequence type as the input.

## sort and stable-sort

```scheme
(sort seq (elt< : :procedure)) => :t
(stable-sort seq (elt< : :procedure)) => :t
```

Return a sorted sequence and preserve the input. Stable sorting preserves the
input order of elements that compare equal.

```scheme
(sort #(10 2 1) <) ;; => #(1 2 10)
```

## sort! and stable-sort!

```scheme
(sort! seq (elt< : :procedure)) => :t
(stable-sort! seq (elt< : :procedure)) => :t
```

Sort destructively. A vector is reordered in place. For lists, retain the returned
head because relinking can change the first pair.
