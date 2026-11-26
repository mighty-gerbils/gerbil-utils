# Copying and configuring ports

```scheme
(import :clan/ports)
```

Set text port conventions or copy a stream through end of input.

## Encoding

```scheme
standard-unix-encoding
(set-port-encoding-standard-unix! port)
(set-current-ports-encoding-standard-unix!)
```

Apply UTF-8 and LF port settings to a single port or the current input, output and
error ports.

## copy-port

```scheme
(copy-port (in : :port) (out : :port))
```

Copy from the current input position to EOF. Selects the byte, character or object
path according to the types of the supplied ports and buffered input.
