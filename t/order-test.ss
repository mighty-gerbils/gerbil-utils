(export order-test)

(import :std/test ../order)

(def order-test
  (test-suite "clan/order"
    (test-case "lexicographic order uses the supplied strict comparison"
      (check (lexicographic<? < [] []) => #f)
      (check (lexicographic<=? < [] []) => #t)
      (check (lexicographic<? > [3] [3 2]) => #t)
      (check (lexicographic<? > [3 2] [3 1]) => #t)
      (check (lexicographic<? > [3 1] [3 2]) => #f))
    (test-case "numeric components and proper prefixes"
      (check (parse-dotted-version "1.02.0") => [1 2 0])
      (check (unparse-dotted-version [1 2 0]) => "1.2.0")
      (check (next-version "1.9") => "1.10")
      (check (dotted-version<? "1.9" "1.10") => #t)
      (check (dotted-version<? "1" "1.0") => #t)
      (check (dotted-version<=? "1.0" "1.00") => #t)
      (check (dotted-version>? "1.0" "1") => #t)
      (check (dotted-version>=? "1" "1.0") => #f))))
