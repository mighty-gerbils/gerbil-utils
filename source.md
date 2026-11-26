# Source files and source locations

```scheme
(import :clan/source)
```

Locate package fixtures at runtime and decode locations supplied by Gambit.

## find-source-file

```scheme
(find-source-file (package : :string) (test-path : :string)) => :string
```

First tries the application source directory, then `pkg/package/test-path` under
`GERBIL_PATH` (default `~/.gerbil`). Returns the first existing path and raises an
error if both searches miss.

## Location decoding

```scheme
(explain-position (n : :integer)) => :list
(explain-location loc) => :t
```

Positive packed positions yield a one-based line and a zero-based column.
Nonpositive positions yield a file offset. A two-element location vector adds its
input to the decoded position. Other location objects pass through.

```scheme
(explain-location #("example.ss" 65538)) ;; => (line: 3 column: 1 in: "example.ss")
```
