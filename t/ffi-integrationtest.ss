(export ffi-integrationtest)

(import :std/test ../ffi)

(def ffi-integrationtest
  (test-suite "clan/ffi"
    (test-case "probe the current process without sending a signal"
      (def pid (getpid))
      (check (and (exact-integer? pid) (positive? pid)) => #t)
      (check (kill pid 0) => 0))))
