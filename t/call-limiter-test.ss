(export call-limiter-test)

(import :std/test ../call-limiter)

(def call-limiter-test
  (test-suite "clan/call-limiter"
    (test-case "returned tickets replenish only after a period"
      (defvalues (advance get return)
        (make-limiter name: 'test now: 0 max-tokens: 2 tokens-per-period: 1 period: 10 timeout: 100))
      (def t0 (get 0 2))
      (check (car t0) => 'ticket)
      (return 0 t0)
      (check (get 0 1) => ['sleep 10])
      (advance 9)
      (check (get 9 1) => ['sleep 1])
      (advance 10)
      (check (car (get 10 1)) => 'ticket)
      (check-exception (get 10 3) true))))
