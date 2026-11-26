# Predicate combinators

```scheme
(import :clan/pred)
```

Build unary predicates from existing procedures.

## complement

```scheme
(complement (pred : :procedure)) => :procedure
```

Returns a predicate that negates the truth value of `(pred x)`.

## conjunction and disjunction

```scheme
(conjunction . predicates) => :procedure
(disjunction . predicates) => :procedure
```

The resulting procedure applies predicates from left to right. Conjunction stops
at the first false result and disjunction at the first true value. With zero
predicates the results are always true and false respectively. A single predicate
is returned directly.

```scheme
((conjunction integer? even?) 4) ;; => #t
```
