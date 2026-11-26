(export exception-test)

(import
  :std/test
  ../exception)

(def (inside0 x) (cons 0 (inside1 x)))

(def (inside1 x) (cons 1 (inside2 x)))

(def (inside2 x) (cons 2 (inside3 x)))

(def (inside3 x) (cons 3 (error 'inside4 x)))

(def exception-test
  (test-suite "test suite for clan/exception"

    (test-case "catch and invoke cont"
      (check-equal?
        (with-catch/cont
         (lambda (exn cont)
           (##continuation-return cont [4]))
         (lambda ()
           (inside0 "arg")))
        [0 1 2 3 4]))

    (test-case "catch and display in context"
      (defvalues (exn cont)
        (with-catch/cont values (lambda () (inside0 "arg"))))
      (def exn-in-ctx (call-with-output-string (lambda (port) (display-exception-in-context exn cont port))))
      (def backtrace (call-with-output-string (lambda (port) (display-continuation-backtrace cont port))))

      ;; The runtime may append a source excerpt or a backtrace, depending
      ;; on its display settings. Check the origin and raised data directly.
      (check exn-in-ctx ? (cut string-contains <> "t/exception-test.ss"))
      (check exn-in-ctx ? (cut string-contains <> "inside4"))
      (check exn-in-ctx ? (cut string-contains <> "\"arg\""))
      (check backtrace ? (cut string-contains <> "clan/t/exception-test#inside3")))))
