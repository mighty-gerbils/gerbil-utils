(export rationaldict-test)

(import :std/test ../rationaldict)

(def rationaldict-test
  (test-suite "clan/pure/dict/rationaldict"
    (test-case "fractional keys and persistent updates"
      (def d (rationaldict (1/3 #f) (-1 'minus) (1/2 6)))
      (def changed (rationaldict-update d 2/4 1+ 0))
      (check (rationaldict-ref changed 1/2) => 7)
      (check (rationaldict-ref d 1/2) => 6)
      (check (rationaldict-keys d) => [-1 1/3 1/2])
      (check (rationaldict-ref d 1/3 (lambda () (error "fallback"))) => #f)
      (check (rationaldict-get d 99 'missing) => 'missing)
      (check (rationaldict-min-key d) => -1)
      (check (rationaldict-max-key d) => 1/2)
      (check (rationaldict-min-key empty-rationaldict 'empty) => 'empty)
      (check (rationaldict-has-key? (rationaldict-remove d 1/3) 1/3) => #f)
      (check (rationaldict-has-key? d 1/3) => #t))
    (test-case "association list and printed representation"
      (def d (list->rationaldict '((1/2 . 10) (2/3 . 20) (1/2 . 30))))
      (check (rationaldict->list d) => '((1/2 . 30) (2/3 . 20)))
      (def repr ((rationaldict->repr-sexpr number->string) d))
      (check repr => '(rationaldict (1/2 "30") (2/3 "20")))
      (check (rationaldict=? d ((repr-sexpr->rationaldict string->number) repr)) => #t)
      (check-exception ((repr-sexpr->rationaldict identity) '(rationaldict (1))) true))))
