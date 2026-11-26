# Comparison assertions

```scheme
(import :clan/assert)
```

Assertions include the operand expressions and their values in the failure diagnostic.

## assert-comparison! and assert-equal!

```scheme
(assert-comparison! pred expr1 expr2)
(assert-equal! expr1 expr2)
```

Evaluate both operands once and check the binary predicate. A false result writes
a diagnostic to the current error port and raises an error. `assert-equal!` uses
`equal?`.

```scheme
(assert-comparison! <= start end)
```

## assert-comparison-helper!

```scheme
(assert-comparison-helper! pred-name expr1 expr2 (pred : :procedure) val1 val2)
```

Implements the comparison for callers that already have expression descriptions
and evaluated operands.
