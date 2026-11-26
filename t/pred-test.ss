(export pred-test)

(import :std/test ../pred)

(def pred-test
  (test-suite "clan/pred"
    (test-case "empty and singleton combinations"
      (check ((conjunction) #f) => #t)
      (check ((disjunction) #t) => #f)
      (check (eq? (disjunction number?) number?) => #t)
      (check ((complement even?) 3) => #t))
    (test-case "short-circuiting at different arities"
      (def (unexpected _) (error "predicate evaluated"))
      (check ((conjunction odd? unexpected) 2) => #f)
      (check ((disjunction odd? unexpected) 3) => #t)
      (check ((conjunction integer? odd? unexpected) 2) => #f)
      (check ((disjunction string? integer? unexpected) 2) => #t))))
