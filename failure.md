# Capturing and raising failures

```scheme
(import :clan/failure)
```

Represent a successful computation as `(Some value)` from `:std/struct/option`, and a
raised object as `(failure object)`.

## failure and result?

```scheme
(failure e) => Failure
(failure? x) => :boolean
(Failure? x) => :boolean
(result? x) => :boolean
```

`Failure` is a transparent exception class. Use `(failure e)` to construct an
instance or match its stored object. `result?` accepts either a failure or a
`some`.

## Capturing a result

```scheme
(call/result (thunk : :procedure)) => :t
(with-result body ...) => :t
```

Runs the thunk or body, wrapping a normal return in `some` or a raised object in
`failure`.

```scheme
(match (with-result (raise 'bad)) ((failure e) e)) ;; => bad
```

## run-result

```scheme
(run-result result) => :t
```

Returns a successful payload or raises the object inside a failure. Passing `#f`
raises `(failure #f)`.
