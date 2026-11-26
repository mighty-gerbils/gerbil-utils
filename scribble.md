# ASCII punctuation for Scribble syntax

```scheme
(import :clan/scribble)
```

The active portion of the experimental Scribble reader provides two punctuation
predicates.

## Punctuation

```scheme
(char-ascii-punctuation? x) => :boolean
(codepoint-ascii-punctuation? (c : :fixnum)) => :boolean
```

Recognize printable ASCII punctuation from code points 33 through 126, excluding
letters and digits. The character form returns false for noncharacters.

```scheme
(char-ascii-punctuation? #\!) ;; => #t
(char-ascii-punctuation? #\9) ;; => #f
```
