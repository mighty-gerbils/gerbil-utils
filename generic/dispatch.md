# Procedural generic dispatch

```scheme
(import :clan/generic/dispatch)
```

Register multimethods by a list of type descriptors, one per argument.

## Creating and binding

```scheme
(make-generic id (default #f)) => generic
(generic? x) => :boolean
(generic-id g) => :t
(generic-bind! g signature method)
```

The optional default method handles a cache miss for which no specialization
applies. Bind a method to a signature such as `[fixnum::t fixnum::t]`.

## Dispatch

```scheme
(generic-dispatch g . args) => :t
(generic-dispatch-next g method . args) => :t
(generic-dispatch1 g a) => :t
(generic-dispatch2 g a b) => :t
(generic-dispatch3 g a b c) => :t
(generic-dispatch4 g a b c d) => :t
(dispatch-error? e) => :boolean
```

Invoke the most specific applicable method. The numbered variants specialize the
calling convention by arity. Next dispatch continues after the supplied method.
Missing dispatch without a default raises a dispatch error.
