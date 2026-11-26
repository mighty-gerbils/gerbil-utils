# Curried functions

```scheme
(import :clan/autocurry)
```

Define functions that consume their arguments one at a time. Each partial
application returns a closure over the arguments supplied so far.

## fn and defn

```scheme
(fn formals body ...)
(defn (name . formals) body ...)
```

A single identifier binds one argument. A list of identifiers builds nested unary
functions. Empty formals evaluate the body immediately. Within the body, functions
passed as arguments can themselves be applied in curried style.

```scheme
(defn (subtract x y) (- x y))
((subtract 8) 3) ;; => 5
(subtract 8 3)   ;; => 5
```

## %app and %app_

```scheme
(%app fun arg ...)
(%app_ . items) => :t
```

Apply arguments successively from the left. A function with no further arguments
is returned as supplied. With no operands, both forms return `identity`. `%app_`
supplies the procedure implementation.
