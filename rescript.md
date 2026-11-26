# Unicode script translations

```scheme
(import :clan/rescript)
```

Translate characters using paired strings. Superscripts, subscripts, mirrored text
and mathematical alphabets are available.

## Applying a translation

```scheme
(superscriptize (s : :string) error?: (error? #f)) => :string
(subscriptize (s : :string) error?: (error? #f)) => :string
(upsidedown (s : :string) error?: (error? #f)) => :string
(leftright (s : :string) error?: (error? #f)) => :string
```

Unmapped characters are copied unless strict mode is requested. Upside-down and
left-right translation also reverse the string.

```scheme
(subscriptize "H2O") ;; => "H₂O"
```

## Alphabets

```scheme
mathbb  smallcaps  fbchange
bold-serif  italic-serif  bold-italic-serif
sans-serif  bold-sans  italic-sans  bold-italic-sans
cursive  cursive-bold  monospace  small-caps
fraktur  fraktur-bold  fullwidth  square
```

`bold` and `italic` are aliases for the corresponding serif translations. These
procedures take the same string and `error?:` arguments. Each alphabet covers its
own subset of characters.

## Building a translation

```scheme
(make-script-table original translated reverse?: (reverse? #f)) => HashTable
(define-script-translation name original translated)
(define-script-translation name original translated reverse?)
```

Pair characters at corresponding positions. Reverse mode installs both directions.
The macro defines the named string procedure, a `name-character` procedure and a
`name-table` hash table.
