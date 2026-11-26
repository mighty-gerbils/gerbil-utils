# Lexicographic and dotted version order

```scheme
(import :clan/order)
```

Compare lists element by element, or compare version strings by their numeric
components.

## Lexicographic comparison

```scheme
(lexicographic<? (element<? : :procedure) (x : :list) (y : :list)) => :boolean
(lexicographic<=? (element<? : :procedure) (x : :list) (y : :list)) => :boolean
```

Supply a strict total order for elements in both procedures. The first unequal
pair decides the order. A proper prefix precedes its extension.

## Dotted version components

```scheme
(parse-dotted-version (s : :string)) => :list
(unparse-dotted-version (components : :list)) => :string
(next-version (version : :string)) => :string
```

Parsing splits on periods and applies `string->number` to each component. Printing
joins numeric representations with periods. `next-version` increments the last
component.

```scheme
(next-version "1.09") ;; => "1.10"
```

## Dotted version comparisons

```scheme
(dotted-version<? (a : :string) (b : :string)) => :boolean
(dotted-version<=? (a : :string) (b : :string)) => :boolean
(dotted-version>? (a : :string) (b : :string)) => :boolean
(dotted-version>=? (a : :string) (b : :string)) => :boolean
```

Compare parsed lists lexicographically. Use numeric version components. Trailing
zero components are significant.

```scheme
(dotted-version<? "2.9" "2.10") ;; => #t
(dotted-version<? "2" "2.0")    ;; => #t
```
