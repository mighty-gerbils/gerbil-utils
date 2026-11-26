(export error-test)

(import :std/test ../error)

(def error-test
  (test-suite "clan/error"
    (test-case "format diagnostics on the current error port"
      (def p (open-output-string))
      (parameterize ((current-error-port p))
        (eprintlnf "count=%d" 3)
        (log-error "reader" "bad input"))
      (check (get-output-string p) => "count=3\nreader: bad input\n"))))
