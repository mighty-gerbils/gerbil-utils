(export debug-test)

(import :std/test ../debug)

(def debug-test
  (test-suite "clan/debug"
    (test-case "tracing preserves multiple values and records the call"
      (def p (open-output-string))
      (def traced (traced-function 'swap (lambda (x y) (values y x)) p))
      (check (call-with-values (lambda () (traced 1 2)) list) => [2 1])
      (check (and (string-contains (get-output-string p) "(swap") #t) => #t))))
