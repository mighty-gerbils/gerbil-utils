# Strongly connected components

```scheme
(import :clan/scc)
```

Partition the reachable part of a directed graph using Dijkstra’s path-based
algorithm.

## strongly-connected-components

```scheme
(strongly-connected-components (starts : :list) (arcs : :procedure)) => :list
```

For each reachable vertex, `arcs` returns its list of successors. The result
contains each reachable vertex in exactly one component. For an edge between
distinct components, the target component precedes the source. Member order within
a component is unspecified. Duplicate starts and edges are allowed.

```scheme
(strongly-connected-components ['build]
  (lambda (v) (if (eq? v 'build) ['compile] []))) ;; => ((compile) (build))
```
