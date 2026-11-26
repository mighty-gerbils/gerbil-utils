(export concurrency-test)

(import :std/test ../concurrency)

(def concurrency-test
  (test-suite "clan/concurrency"
    (test-case "retry count and failure arguments without a clock dependency"
      (def attempts 0)
      (check (retry/function retry-window: 0 max-window: 0 max-retries: 2
               (lambda (fail) (set! attempts (1+ attempts)) (fail 'failed attempts))
               list) => ['failed 3])
      (check attempts => 3)
      (check (retry/function retry-window: 0 max-window: 0 max-retries: 0
               (lambda (_) 'done) (lambda args (error "unexpected failure" args))) => 'done))
    (test-case "serialized callback keeps multiple return values"
      (def f (sequentialize/mutex 'test (lambda (x y) (values y x))))
      (check (call-with-values (lambda () (f 1 2)) list) => [2 1]))))
