(export assert-test)

(import :std/test ../assert)

(def assert-test
  (test-suite "clan/assert"
    (test-case "each operand evaluated once"
      (def n 0)
      (def (counted x) (set! n (1+ n)) x)
      (assert-comparison! < (counted 1) (counted 2))
      (check n => 2)
      (assert-equal! [1 2] '(1 2)))
    (test-case "failed comparison is reported"
      (def p (open-output-string))
      (parameterize ((current-error-port p))
        (check-exception (assert-equal! 1 2) true))
      (check (and (string-contains (get-output-string p) "Comparison failed") #t) => #t))))
