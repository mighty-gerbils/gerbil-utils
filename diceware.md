# Diceware word lists

```scheme
(import :clan/diceware)
```

A list for N dice contains 6ᴺ entries. The first field encodes the index as N die
faces, each from 1 through 6.

## Index conversion

```scheme
(diceware-index<-string (faces : :string)) => :integer
(string<-diceware-index (index : :integer) (n-dice : :integer)) => :string
(char+ (char : :char) (offset : :integer)) => (Maybe :char)
```

Indices are zero-based. The rightmost die changes fastest. The character helper
adds to a character code and returns false outside the supported code range.

```scheme
(string<-diceware-index 6 2) ;; => "21"
```

## Reading and writing

```scheme
(parse-diceware-file file) => :vector
(dump-diceware-file path-and-settings (words : :vector))
diceware-file
(get-diceware-words) => :vector
```

Each line has a fixed-width index, a space, and a printable ASCII word. Entries
are in increasing index and word order. The writer derives the width from the
vector length. `diceware-file` reads `DICEWARE_FILE` at module load and
`get-diceware-words` caches its parsed contents.

## Word selection

```scheme
(diceware-word (index #f)) => :string
(diceware-phrase (n-words 20)) => :string
```

Supply an index for deterministic selection. Without an index the module uses the
default pseudorandom source. A phrase joins the selected words with single spaces.
