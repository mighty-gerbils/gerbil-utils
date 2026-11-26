# Generic procedures

```scheme
(import :clan/generic)
```

Dispatch a procedure call on the runtime types of multiple arguments. This module
re-exports the definition macros and the procedural dispatch interface.

## Defining a generic

```scheme
(defgeneric name default-method)
(defmethod (name (arg type) ...) body ...)
```

The optional default handles calls without a matching specialization. A method
names its generic and the argument types it accepts. See [definition
macros](generic/macros.md) and [procedural dispatch](generic/dispatch.md).

```scheme
(defgeneric combine)
(defmethod (combine (a :string) (b :string)) (string-append a b))
(combine "ab" "cd") ;; => "abcd"
```
