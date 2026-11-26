(export testing-test)

(import :std/test ../testing)

(def testing-test
  (test-suite "clan/testing"
    (test-case "module names and test directory recognition"
      (check (test-dir? "pkg/nested/t") => #t)
      (check (test-dir? "pkg/testing") => #f)
      (check (dep-dir? "pkg/dep") => #t)
      (check (test-symbol "clan/t/base-test") => 'clan/t/base-test#base-test)
      (check (make-test-name "existing") => "existing"))
    (test-case "save and restore a random source"
      (def rs (make-random-source))
      (def saved (0x<-random-source rs))
      (def first (random-source-make-integers rs))
      (def sample (map (lambda (_) (first 1000000)) [1 2 3]))
      (random-source<-0x! saved rs)
      (check (map (lambda (_) (first 1000000)) [1 2 3]) => sample))))
