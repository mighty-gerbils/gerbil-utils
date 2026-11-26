(export random-test)

(import
  :std/format :std/test
  ../random)

(def random-test
  (test-suite "test suite for clan/random"
    (test-case "degenerate distributions and shuffle boundaries"
      (check (random-uint 1) => 0)
      (check (dice 0 6) => 0)
      (check (dice 3 1) => 3)
      (check (n-random-chars 3 "x") => "xxx")
      (check (shuffle-list [1 2 3] 0) => [])
      (check (list-sort < (shuffle-list [1 1 2 3])) => [1 1 2 3]))
    (test-case "test random-uint"
      (check-equal? (<= 0 (random-uint 100) 99) #t))))
