;; Tests for clan/sort, vendored from gerbil v0.18 std/sort (v0.19-TODIE-std/sort.ss).
;; Upstream had no Gerbil test, only Olin Shivers' scsh harness sort/test.scm, which loops forever
;; and mails failures. This ports its checks with a bounded number of iterations:
;; - unstable sorts agree with each other and produce sorted output;
;; - stable sorts agree with a stable insertion sort under a comparison with ties.
(export sort-test)

(import :std/test
        ../sort)

;; Deterministic pseudo-random generator (LCG), so failures are reproducible.
(def (make-rand seed)
  (lambda (n)
    (set! seed (modulo (+ (* seed 1103515245) 12345) 2147483648))
    (modulo (quotient seed 65536) n)))

;; For testing stable sort -- 3 & 2 compare the same.
(def (my< x y) (< (quotient x 2) (quotient y 2)))

;; Reference stable insertion sort on lists.
(def (insert-sort lst elt<)
  (def (insert x sorted)
    (cond ((null? sorted) [x])
          ((elt< x (car sorted)) (cons x sorted))
          (else (cons (car sorted) (insert x (cdr sorted))))))
  (foldl insert [] lst))

(def (sorted? lst elt<)
  (or (null? lst) (null? (cdr lst))
      (and (not (elt< (cadr lst) (car lst))) (sorted? (cdr lst) elt<))))

(def (random-list rand size)
  (let lp ((i 0) (r []))
    (if (= i size) r (lp (1+ i) (cons (rand (* 10 (max 1 size))) r)))))

(def sort-test
  (test-suite "test suite for clan/sort"
    (test-case "edge cases"
      (check (sort [] <) => [])
      (check (sort #() <) => #())
      (check (sort! [] <) => [])
      (check (stable-sort [] <) => [])
      (check (stable-sort! [] <) => [])
      (check (sort [1] <) => [1])
      (check (sort #(1) <) => #(1))
      (check (sort [3 1 2] <) => [1 2 3])
      (check (sort #(3 1 2) <) => #(1 2 3))
      (check (sort ["b" "c" "a"] string<?) => ["a" "b" "c"])
      (check-exception (sort [1 2] 'not-a-procedure) true)
      (check-exception (sort "not a sequence" <) true))

    (test-case "sort does not modify its argument"
      (def l [5 3 4 1 2])
      (def v (vector 5 3 4 1 2))
      (check (sort l <) => [1 2 3 4 5])
      (check (sort v <) => #(1 2 3 4 5))
      (check (stable-sort l <) => [1 2 3 4 5])
      (check (stable-sort v <) => #(1 2 3 4 5))
      (check l => [5 3 4 1 2])
      (check v => #(5 3 4 1 2)))

    (test-case "sort! on a vector sorts in place"
      (def v (vector 5 3 4 1 2))
      (sort! v <)
      (check v => #(1 2 3 4 5))
      (def w (vector 5 3 4 1 2))
      (stable-sort! w <)
      (check w => #(1 2 3 4 5)))

    (test-case "random unstable sorts"
      (def rand (make-rand 42))
      (for-each
        (lambda (_)
          (let* ((l (random-list rand (rand 100)))
                 (expected (list-sort < l)))
            (check (sort l <) => expected)
            (check (vector->list (sort (list->vector l) <)) => expected)
            (check (sort! (list-copy l) <) => expected)
            (check (vector->list (sort! (list->vector l) <)) => expected)
            (check (sorted? expected <) => #t)))
        (iota 200)))

    (test-case "random stable sorts"
      (def rand (make-rand 1729))
      (for-each
        (lambda (_)
          (let* ((l (random-list rand (rand 100)))
                 (expected (insert-sort l my<)))
            (check (stable-sort l my<) => expected)
            (check (vector->list (stable-sort (list->vector l) my<)) => expected)
            (check (stable-sort! (list-copy l) my<) => expected)
            (check (vector->list (stable-sort! (list->vector l) my<)) => expected)
            ;; list sort is a merge sort, hence stable too
            (check (sort l my<) => expected)))
        (iota 200)))))
