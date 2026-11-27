(export maybe-test)

(import :std/test ../maybe (only-in :std/struct/option Some))

(def maybe-test
  (test-suite "clan/maybe"
    (test-case "conversions preserve present values"
      (check (Option<-Maybe #f) => #f)
      (check (Option<-Maybe []) => (Some []))
      (check (OrVoid<-Maybe #f) => (void))
      (check (OrVoid<-Maybe 0) => 0)
      (check (list<-maybe #f) => [])
      (check (list<-maybe []) => [[]]))
    (test-case "Option<-Maybe and Maybe<-Option round-trip present values"
      (check (Maybe<-Option #f) => #f)
      (check (Maybe<-Option (Some 0)) => 0)
      (check (Maybe<-Option (Option<-Maybe [])) => []))
    (test-case "accessors and lazy callbacks"
      (def (unexpected . args) (error "unexpected call" args))
      (check-exception (maybe-ref #f) true)
      (check (maybe-ref 0) => 0)
      (check (maybe-get #f 42) => 42)
      (check (maybe-get/default #f (lambda () 42)) => 42)
      (check (maybe-get/default [] unexpected) => [])
      (check (map/maybe unexpected #f) => #f)
      (check (map/maybe 1+ 0) => 1)
      (check (bind/maybe #f unexpected) => #f)
      (check (bind/maybe 0 (lambda (_) #f)) => #f)
      (def seen [])
      (for-each/maybe unexpected #f)
      (for-each/maybe (lambda (x) (set! seen (cons x seen))) 0)
      (check seen => [0]))
    (test-case "list traversal stops at the first false result"
      (def seen [])
      (check (list-map/maybe 1+ []) => [])
      (check (list-map/maybe 1+ [1 2]) => [2 3])
      (check (list-map/maybe (lambda (x) (set! seen (cons x seen)) x) [1 #f 2]) => #f)
      (check seen => [#f 1]))))
