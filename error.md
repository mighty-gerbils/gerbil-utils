# Error output and process exit

```scheme
(import :clan/error)
```

Write diagnostics to the current error port using Gerbil’s percent-style format
directives.

## Writing diagnostics

```scheme
(eprintlnf (fmt : :string) . args)
(log-error what exn)
current-error-context
```

The formatted writer appends a newline. `log-error` prints the description and the
rendered exception. The context parameter initially contains the empty list.

## Raising or exiting

```scheme
(warn-and-err (fmt : :string) type . args)
(abort! code (fmt : :string) . args)
```

The first procedure prints using `type` and the remaining arguments, then calls
`error` with them. The second prints a message and exits with the supplied code.
