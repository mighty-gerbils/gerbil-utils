# Generic definition macros

```scheme
(import :clan/generic/macros)
```

Define generic procedures and attach specialized methods in source.

## defgeneric and defmethod

```scheme
(defgeneric name)
(defgeneric name default-method)
(defmethod (name (arg type) ...) body ...)
```

A generic can be called as an ordinary procedure and has a dispatch table named
`name::t`. Each method registers a type signature with that table. The macro also
accepts Gerbil’s ordinary method definition syntax.
