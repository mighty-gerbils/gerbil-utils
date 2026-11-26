# Reading and writing JSON

```scheme
(import :clan/json)
```

Clan reads objects as hash tables with string keys and arrays as lists. Its writer
sorts object keys.

## Conversion

```scheme
clan-json-read-options
clan-json-write-options
(json<-string (s : :string)) => :t
(string<-json obj) => :string
(json<-port port) => :t
(json-normalize obj) => :t
(write-json-ln obj (port (current-output-port)))
```

Normalize by writing a value and reading it back with the clan options. The line
writer appends a newline.

## Lazy decoding

```scheme
(lazy-json<-string s (decode identity)) => :promise
(read-lazy-json-line port (decode identity)) => :promise
```

Defer parsing and the optional transformation until the promise is forced. The
line helper reads the line immediately.

## Files

```scheme
(read-file-json path . settings) => :t
(write-file-json path obj . settings)
(parse-json-file decode path) => :t
```

Read or replace a JSON file. `parse-json-file` applies a decoder to the parsed value.

## Object lookup

```scheme
(json-key=? a b) => :boolean
(json-object-get obj key (default #f)) => :t
(json-object-ref obj key) => :t
(json-object-ref obj key (fallback : :procedure)) => :t
```

Accept hash tables and AList objects with string or symbol keys. Matching treats a
string and a symbol with the same name as equivalent. A missing key returns the
supplied default for `get`, or invokes the thunk for `ref`. Omitting that thunk
makes a missing key an error.

```scheme
(json-object-get (json<-string "{\"a\":false}") 'a 42) ;; => #f
```
