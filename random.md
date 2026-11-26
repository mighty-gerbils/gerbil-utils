# Random integers, characters and permutations

```scheme
(import :clan/random)
```

Draw individual values or assemble lists and strings from repeated draws.

## Numbers and dice

```scheme
(random-uint end) => :integer
(dice (n 1) (sides 6)) => :integer
(randomize! (rs default-random-source))
```

For positive `end`, `random-uint` returns an integer from zero through `end - 1`
by reducing extra random bytes modulo `end`. Dice returns the sum of N rolls
numbered from 1 to `sides`.

```scheme
(dice 0 6) ;; => 0
(dice 3 1) ;; => 3
```

## Strings

```scheme
(random-char (bag : :string)) => :char
(n-random-chars n (bag : :string)) => :string
all-alphanumerics
(six-alphanumerics) => :string
(generate-OKCoin-password) => :string
```

Choose characters by position in a nonempty bag. The convenience generators return
six alphanumerics or 32 characters from the preset password alphabet.

## Lists

```scheme
(generate-list n (generate-element : :procedure)) => :list
(shuffle-list (items : :list) (n #f)) => :list
```

Generate N elements by calling a thunk. Shuffle draws without replacement from all
items by default. Passing N limits the input to its first N elements and permutes
that prefix.
