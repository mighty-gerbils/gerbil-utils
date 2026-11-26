# Least-cost graph paths

```scheme
(import :clan/astar)
```

Represent a frontier entry as `[cost state . previous-states]` and each outgoing
edge as `(incremental-cost . destination)`. Use nonnegative edge costs.

## A*

```scheme
(A* starts: (starts : :list) arcs: (arcs : :procedure)) => :procedure
(A* starts: (starts : :list) arcs: (arcs : :procedure) bests: (bests : :procedure)) => :procedure
```

Expands reachable states in increasing cost order. The optional `bests` procedure
receives a state and a thunk to record and expand its first path. The default
memoizes that thunk by state. Query the returned procedure with a state and a
missing-state thunk. Paths run from destination back to origin.

```scheme
(def (edges v) (if (eq? v 'a) '((2 . b)) []))
(def best (A* starts: '((0 a)) arcs: edges))
(best 'b (lambda () 'unvisited)) ;; => (2 b a)
```

## A*2

```scheme
(A*2 starts: starts ends: ends +arcs: outgoing -arcs: incoming) => :pair
```

Searches forward from the starts and backward from the ends. Supply reverse edges
with matching costs. A found path is returned in forward order with its cost at
the head. The no-path result is `(+inf.0 . #f)`.
