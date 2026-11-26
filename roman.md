# Roman numerals

```scheme
(import :clan/roman)
```

Format decimal integers using uppercase Roman numerals and subtractive notation.

## roman-numeral<-integer

```scheme
(roman-numeral<-integer (n : :fixnum)) => :string
```

Accepts exact integers from 1 through 3999 inclusive. Values outside that domain
raise an error.

```scheme
(roman-numeral<-integer 1994) ;; => "MCMXCIV"
```

## roman-numeral<-digit

```scheme
(roman-numeral<-digit (digit : :fixnum) (i : :string := "I")
                      (v : :string := "V") (x : :string := "X")) => :string
```

Renders one decimal digit using the supplied unit, five-unit, and ten-unit
strings. Zero produces an empty string.

```scheme
(roman-numeral<-digit 4 "C" "D" "M") ;; => "CD"
```
