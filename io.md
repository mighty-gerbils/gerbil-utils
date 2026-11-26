# Binary integer and bytevector I/O

```scheme
(import :clan/io)
```

Read and write fixed-width or self-delimiting integers on binary ports. Multi-byte
unsigned payloads use big-endian byte order.

## Fixed-width integers and bytevectors

```scheme
(marshal-uint16 n port)
(unmarshal-uint16 port) => :fixnum
(marshal-sized16-u8vector (v : :u8vector) port)
(unmarshal-sized16-u8vector port) => :u8vector
(unmarshal-n-u8 size port) => :u8vector
(read-uint-u8vector width in) => :integer
(write-uint-u8vector x width out)
```

The sized form prefixes the payload with its two-byte length. The fixed-width
reader requires the requested number of bytes. `read-u8vector*` and
`write-u8vector*` accept an empty buffer and return zero in that case.

## Self-delimiting integers

```scheme
(read-varint in) => :integer
(write-varint (n : :integer) out)
(read-varuint in) => :integer
(write-varuint (n : :integer) out)
```

Use the matching signed or unsigned pair. Signed integers from −64 to 63 and
unsigned integers from 0 to 127 occupy a single byte. Larger values include a
length prefix. The decoder checks for redundant encodings.

```scheme
((u8vector<-<-marshal write-varint) -65) ;; => #u8(191 191)
```

## Adapting codecs

```scheme
(u8vector<-<-marshal marshal) => :procedure
(<-u8vector<-unmarshal unmarshal) => :procedure
(marshal<-u8vector<- encode) => :procedure
(unmarshal<-<-u8vector decode width) => :procedure
```

The first two wrap port codecs as bytevector codecs. The unmarshal wrapper
requires exactly one value consuming the entire input. The other two adapt a
bytevector encoder or fixed-width decoder for use with ports.
