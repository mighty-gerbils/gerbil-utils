# Command-line JSON input and backtraces

```scheme
(import :clan/cli)
```

Use these helpers when a command accepts JSON from an argument, standard input or
a file.

## json<-cli-input

```scheme
(json<-cli-input (input : :string)) => :t
```

A lone hyphen reads the current input port. A first character of `[`, `{`, double
quote, decimal digit or minus selects inline JSON. Other strings are filenames,
including strings such as `"false"`. Parsing uses the conventions of `:clan/json`.

```scheme
(json<-cli-input "[0,false]") ;; => (0 #f)
```

## Backtrace option

```scheme
getopt-spec/backtrace
process-opts/backtrace
```

The first list contributes a `--backtrace` flag to a getopt grammar. The second
contains a procedure that consumes its `backtrace` key from the parsed option
table and sets `dump-stack-trace?`.
