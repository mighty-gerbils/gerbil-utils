(export scc-test)
(import :std/test ../scc)

;; Compare component membership independently of traversal order.
(def (same-members? xs ys)
  (and (= (length xs) (length ys))
       (andmap (lambda (y) (memv y xs)) ys)
       #t))

(def scc-test
  (test-suite "clan/scc"
    (test-case "empty graph"
      (check (strongly-connected-components '() (lambda (v) (error "unexpected visit" v)))
             => '()))
    (test-case "cycles, self-loops and edges to completed components"
      (def graph #((1) (2) (0) (1 3) (0 4) (5) (3 6) (4 6)))
      (def parts (strongly-connected-components '(0 1 2 3 4 5 6 7)
                                                (lambda (v) (vector-ref graph v))))
      (check (same-members? (car parts) '(0 1 2)) => #t)
      (check (cdr parts) => '((3) (4) (5) (6) (7))))
    (test-case "an edge into an earlier DFS branch merges active components"
      (def graph #((1 2) (0) (3) (1)))
      (def parts (strongly-connected-components '(0 0) (lambda (v) (vector-ref graph v))))
      (check (length parts) => 1)
      (check (same-members? (car parts) '(0 1 2 3)) => #t))
    (test-case "false vertex and repeated edges"
      (check (strongly-connected-components '(a) (lambda (v) (if v '(#f #f) '())))
             => '((#f) (a))))))
