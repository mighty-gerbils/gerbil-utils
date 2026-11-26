(export roman-test)

(import :std/test ../roman)

(def roman-test
  (test-suite "clan/roman"
    (test-case "decimal places and subtractive notation"
      (check (map roman-numeral<-digit [0 1 2 3 4 5 6 7 8 9])
             => ["" "I" "II" "III" "IV" "V" "VI" "VII" "VIII" "IX"])
      (check (roman-numeral<-digit 9 "X" "L" "C") => "XC")
      (check (map roman-numeral<-integer [1 44 900 1994 3999])
             => ["I" "XLIV" "CM" "MCMXCIV" "MMMCMXCIX"]))
    (test-case "range and exactness"
      (check-exception (roman-numeral<-digit 10) true)
      (for-each (lambda (n) (check-exception (roman-numeral<-integer n) true))
                [0 -1 4000 1/2 2.0]))))
