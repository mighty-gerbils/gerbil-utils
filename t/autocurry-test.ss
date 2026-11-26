(export autocurry-test)

(import :std/test ../autocurry)

(def autocurry-test
  (test-suite "clan/autocurry"
    (test-case "partial application and higher-order arguments"
      (defn (subtract x y) (- x y))
      (defn (twice f x) (f (f x)))
      (check ((subtract 8) 3) => 5)
      (check (subtract 8 3) => 5)
      (check (twice (subtract 8) 3) => 3)
      (check (%app (fn (x y) (list x y)) 'a 'b) => '(a b))
      (check (%app 42) => 42)
      (check ((%app) 'x) => 'x)
      (check (fn () 42) => 42))))
