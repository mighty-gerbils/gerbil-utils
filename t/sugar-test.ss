;; Ported from the relevant parts of gerbil v0.18 std/sugar-test.ss (v0.19-TODIE-std/sugar-test.ss):
;; only the test cases for the bits of :std/sugar that v0.19 lacks and clan vendors: is, if-let, when-let.
;; The rest of :std/sugar is either in v0.19 (try/catch/while/until/hash/with-id in the prelude,
;; ignore-errors in :std/error, let-hash in :std/hash/misc) or unused by clan.
(export sugar-test)

(import :std/test
        :std/iter
        :std/list/list-builder
        :std/number/decimal
        :std/text/parser/char-set
        ../sugar)

(def sugar-test
  (test-suite "test suite for clan/sugar"
    (test-case "test is"
      (check ((is 1+ 3) 2)                => #t)
      (check ((is 1+ number?) 0)          => #t)
      (check ((is symbol->string "a") 'a) => #t)
      (check ((is 1+ 3 test: eqv?) 2)     => #t)
      (check ((is 2) 2)                   => #t)
      (check ((is 'a test: eq?) 'a)       => #t)
      (check ((is 2.0) 2.0)               => #t)
      (check ((is "a") "a")               => #t))

    (test-case "if-let"
      (def (foo a b c)
        (if-let ((x (char-ascii-digit a))
                 (y (char-ascii-digit b))
                 (z (char-ascii-digit c)))
          (+ x y z)
          -1))
      (check (foo #\1 #\2 #\3) => 6)
      (check (foo #\1 #\A #\3) => -1))

    ;; Not upstream: the single-binding (if-let (id expr) then else) form, as used by clan/stateful-avl-map.
    (test-case "if-let single binding"
      (def (sq c) (if-let (x (char-ascii-digit c)) (* x x) -1))
      (check (sq #\3) => 9)
      (check (sq #\A) => -1))

    (test-case "when-let"
      (def h (hash (1 "foo") (3 "bar") (4 "baz")))
      (check
       (with-list-builder (c)
         (for (n (in-range 1000))
           (when-let ((p (power-of-5 n))
                      (x (hash-get h p)))
             (c [n x])))) => [[5 "foo"] [125 "bar"] [625 "baz"]]))))
