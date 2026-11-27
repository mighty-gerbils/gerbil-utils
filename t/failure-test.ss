(export failure-test)

(import
  :std/test
  :std/struct/option
  ../failure)

(def failure-test
  (test-suite "test suite for clan/failure"
    (test-case "simple failure"
      (check (match (failure "foo") ((failure x) x)) => "foo")
      (check (match ((cut <> "foo") failure) ((failure) 2)) => 2)
      (check (failure? (failure "foo")) => #t)
      (check (failure? (Some "foo")) => #f)
      (check (option? (failure "foo")) => #f) ;; failure is not an option!
      (check (result? (Some "foo")) => #t)
      (check (result? (failure "foo")) => #t)
      (check (result? "foo") => #f)
      (check (call/result (lambda () "foo")) => (Some "foo"))
      (check (call/result (cut raise "foo")) => (failure "foo"))
      (check (with-result "foo") => (Some "foo"))
      (check (with-result (raise "foo")) => (failure "foo"))
      (check (run-result (Some "foo")) => "foo")
      (check-exception (run-result (failure "foo")) (cut equal? "foo" <>))
      (check-exception (run-result #f) failure?))))
