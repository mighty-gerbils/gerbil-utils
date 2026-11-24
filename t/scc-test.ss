(export scc-test)

(import
  :std/srfi/1 :std/sugar :std/test
  ../base ../scc)

(def scc-test
  (test-suite "test suite for clan/scc"
    (test-case "test graph"
      (define graph #((1) (2) (0) (1 3) (0 4) (5) (3 6) (4 6)))
      #;(check (strongly-connected-components graph)
             => '((0 1 2) (3) (4) (5) (6) (7)))
      (void))))
