# String utilities

```scheme
(import :clan/string)
```

Trim and align text, or interpolate named substitutions into a string.

## Trimming and padding

```scheme
(string-trim-both (s : :string) (pred : :procedure := char-whitespace?)) => :string
(string-trim-spaces (s : :string)) => :string
(string-pad-right (s : :string) (n : :fixnum) (char : :char := #\space)) => :string
(co-pad-strings (strings : :list)) => :list
```

Trim matching characters from both ends. `string-trim-spaces` uses
`char-strict-whitespace?`. Right padding truncates or pads to exactly N
characters. List padding extends every string to the length of the longest one.

## string-interpolate

```scheme
(string-interpolate (s : :string) (f : :procedure)) => :string
```

Replace each `${name}` with the string returned by `(f name)`, and each `$$` with
a literal dollar sign. The first closing brace ends the name. An unclosed
substitution raises an error.

```scheme
(string-interpolate "${user} owes $$5" string-upcase) ;; => "USER owes $5"
```
