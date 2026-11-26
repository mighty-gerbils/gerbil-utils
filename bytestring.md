# Strings and lines of bytes

```scheme
(import :clan/bytestring)
```

Use these procedures for Latin-1 text and LF-delimited binary input. Byte ranges
use zero-based indices with an exclusive end.

## byte?, b and c

```scheme
(byte? x) => :boolean
(b x) => :t
(c x) => :t
```

A byte is a fixnum from 0 through 255. `b` converts a character to its integer
code or a string to Latin-1 bytes, and passes bytes and u8vectors through. `c`
converts a byte to a character or a u8vector to a Latin-1 string, and passes
characters and strings through.

```scheme
(b "é") ;; => #u8(233)
```

## Line endings

```scheme
+bcr+
+blf+
+bcrlf+
+bline-endings+
+bstrict-line-endings+
```

The first three are the CR, LF and CRLF byte sequences. The two vectors contain
LF, CR, CRLF and CRLF, LF respectively.

## u8vector-value-index

```scheme
(u8vector-value-index (val : :fixnum) (bs : :u8vector)
                      (start : :fixnum := 0) (end : :fixnum := (u8vector-length bs))) => (Maybe :fixnum)
```

Returns the first matching byte index in the range, or `#f`.

## for-byte-lines

```scheme
(for-byte-lines (port : :port) (f : :procedure))
buffer-length
```

Calls `f` once per line, with a u8vector the callback can retain. LF is discarded.
CR and all other bytes are preserved. A final unterminated line is delivered. An
empty stream or the position after a final LF contributes no line. Reads use
chunks of `buffer-length` bytes.

## Counting newlines

```scheme
(count-lines/u8vector (bytes : :u8vector) (start : :fixnum) (end : :fixnum)) => :fixnum
(count-lines/port (port : :port)) => :fixnum
```

Counts LF bytes in the range or from the current port position through EOF. A
trailing fragment without LF contributes zero.

## vector-member

```scheme
(vector-member x (vec : :vector)) => (Maybe :fixnum)
```

Returns the first index whose element is `equal?` to `x`, or `#f`.
