# Opaque data and exception handling

```scheme
(import :clan/private-data)
```

Define a structure whose normal printed representation hides its slots.

## defprivate-struct

```scheme
(defprivate-struct name (slot ...))
```

Defines a constructor `name`, a predicate `name?`, and a destructuring macro
`with-name`. If an exception escapes the body, the macro raises a
`PrivateDataError` containing the wrapper and original exception class.

```scheme
(defprivate-struct token (text))
(with-token ((s) (token "abc")) (string-length s)) ;; => 3
```

## new-struct-functions

```scheme
(new-struct-functions name (slot ...)) => (values :procedure :procedure :procedure)
```

Returns a constructor, a procedure that calls a callback with the slots of an
instance, and an instance predicate.

## PrivateDataError

```scheme
PrivateDataError
(PrivateDataError? x) => :boolean
```

Exception class and predicate for errors raised through the private destructuring
form.
