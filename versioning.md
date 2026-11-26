# Software version layers

```scheme
(import :clan/versioning)
```

An application can identify its own version and the software layers it runs on.
Layers are stored newest first.

## Layer registration and lookup

```scheme
software-layers
(register-software (name : :string) (version : :string))
(software-name) => :string
(software-version) => :string
(layer-version (name : :string)) => (Maybe :string)
```

Registration prepends a name/version pair and updates the Gerbil greeting. The
zero-argument accessors describe the top layer. Named lookup returns false for a
missing layer.

```scheme
(layer-version "no-such-layer") ;; => #f
```

## Formatting

```scheme
(software-identifier complete: (complete #f) layer: (layer #f)) => :string
(show-version complete: (complete #f) layer: (layer #f) port: (port (current-output-port)))
```

Start at the top or at the specified existing layer. With `complete: #t`, include
all layers below it. `show-version` writes the identifier followed by a newline.

## machine-name

```scheme
(machine-name) => :string
```

Returns the operating system hostname, cached on first use.
