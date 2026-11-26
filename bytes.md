# Bytevector operations

```scheme
(import :clan/bytes)
```

These operations work on Gambit u8vectors.

## u8vector-reverse

```scheme
(u8vector-reverse (b : :u8vector)) => :u8vector
```

Returns a fresh u8vector containing the input bytes in reverse order.

```scheme
(u8vector-reverse #u8(0 128 255)) ;; => #u8(255 128 0)
```

## u8vector-prefix?

```scheme
(u8vector-prefix? (pre : :u8vector) (b : :u8vector)) => :boolean
```

Returns true if the first bytes of `b` equal `pre`. The empty u8vector is a prefix
of every u8vector.
