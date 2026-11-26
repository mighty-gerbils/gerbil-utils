# Printing source representations

```scheme
(import :clan/repr)
```

Produce Gerbil text that can often be read and evaluated to reconstruct a value.
Custom types can supply a `:pr` method.

## Printing

```scheme
(repr obj (options (current-representation-options))) => :string
(pr obj (port (current-output-port)) (options (current-representation-options)))
(prn obj (port (current-output-port)) (options (current-representation-options)))
(print-representation obj (port (current-output-port)) (options (current-representation-options)))
```

Return the representation as a string or write it to a port. `prn` adds a newline.
`pr` is an alias for `print-representation`.

```scheme
(repr 42) ;; => "42"
```

## Customization and fallback

```scheme
representable
current-representation-options
default-representation-options
(unrepresentable-object-string? s)
(print-unrepresentable-object obj (port (current-output-port)) (options (current-representation-options)))
```

A fallback can refer to the live object through a Gambit serial number. Such a
reference depends on the originating runtime.

## display-separated

```scheme
(display-separated items (port (current-output-port)) prefix: (prefix "") separator: (separator " ")
                   separate-prefix?: (separate? #f) suffix: (suffix "") display-element: (printer display))
```

Write a prefix, elements interspersed with separators, and a suffix. The element
printer receives an element and port.
