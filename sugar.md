# Predicate and binding forms

```scheme
(import :clan/sugar)
```

These macros support predicate construction and conditional binding.

## is

```scheme
(is value) => :procedure
(is value test: comparator) => :procedure
(is transform expected) => :procedure
(is transform expected test: comparator) => :procedure
```

The one-value form builds an equality predicate. With a transformation, test its
output. A procedure in the expected position of the transforming form is itself
used as the predicate.

```scheme
(find (is cdr 5) '((a . 2) (b . 5))) ;; => (b . 5)
```

## if-let and when-let

```scheme
(if-let ((id expr) ...) then else)
(when-let ((id expr) ...) body ...)
```

Evaluate bindings in order. A false value stops the sequence and selects the else
branch. Otherwise the final branch or body sees all the bindings. A single binding
can be written as `(id expr)`.
