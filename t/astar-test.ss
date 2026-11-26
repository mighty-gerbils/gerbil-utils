(export astar-test)

(import :std/test ../astar)

(def astar-test
  (test-suite "clan/astar"
    (test-case "a cheaper indirect path beats an expensive direct edge"
      (def (arcs state)
        (case state ((a) '((8 . c) (1 . b))) ((b) '((2 . c))) (else [])))
      (def best (A* starts: '((0 a)) arcs: arcs))
      (check (best 'c (lambda () (error "unvisited"))) => '(3 c b a))
      (check (best 'a (lambda () (error "unvisited"))) => '(0 a))
      (check (A*2 starts: '((0 a)) ends: '((0 c)) +arcs: arcs
                  -arcs: (lambda (s) (case s ((c) '((8 . a) (2 . b))) ((b) '((1 . a))) (else []))))
             => '(3 a b c)))
    (test-case "the forward search exhausts before the end is popped"
      (def (none _) [])
      (check (A*2 starts: '((0 a)) ends: '((0 a)) +arcs: none -arcs: none)
             => '(0 a))
      (check (A*2 starts: '((0 a)) ends: '((0 b))
                  +arcs: (lambda (s) (if (eq? s 'a) '((0 . b)) []))
                  -arcs: (lambda (s) (if (eq? s 'b) '((0 . a)) [])))
             => '(0 a b)))
    (test-case "disconnected frontiers"
      (check (A*2 starts: '((0 a)) ends: '((0 b)) +arcs: (lambda (_) []) -arcs: (lambda (_) []))
             => (cons +inf.0 #f)))))
