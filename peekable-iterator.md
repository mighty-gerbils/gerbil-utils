# Peekable iterators

```scheme
(import :clan/peekable-iterator)
```

A peekable iterator can inspect one upcoming element and still yield it on the
next advancing read.

## Construction

```scheme
(:peekable-iter obj) => peekable-iterator
(peekable-iterator? x) => :boolean
```

Wrap a Gerbil iterable or iterator, string or input port. The wrapper implements
the standard Iterator interface.

## Reading

```scheme
(peek it (default #!eof)) => :t
(next! it (default #!eof)) => :t
(end? it) => :boolean
(fini! it) => :void
```

Peeking fills the one-element cache. Repeated peeks return its value until
advancing. At exhaustion the readers use the supplied default. Finalizing marks
the wrapper ended and drops its iterator reference.

```scheme
(def it (:peekable-iter [#f 2]))
(peek it)  ;; => #f
(next! it) ;; => #f
(next! it) ;; => 2
```

## Typed operations

```scheme
(peekable-iterator-peek (it : peekable-iterator) (default #!eof)) => :t
(peekable-iterator-next! (it : peekable-iterator) (default #!eof)) => :t
(peekable-iterator-end? (it : peekable-iterator)) => :boolean
(peekable-iterator-fini! (it : peekable-iterator)) => :void
(keep-raising obj) => :procedure
```

The prefixed operations act directly on the wrapper. `keep-raising` constructs a
callback that raises a specified object.
