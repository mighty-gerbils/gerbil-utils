(export orfalse-test)

(import :std/test ../orfalse ../option)

(def orfalse-test
  (test-suite "clan/orfalse"
    (test-case "conversions preserve present values"
      (check (Option<-OrFalse #f) => #f)
      (check (Option<-OrFalse []) => (some []))
      (check (Maybe<-OrFalse #f) => (void))
      (check (Maybe<-OrFalse 0) => 0)
      (check (list<-orfalse #f) => [])
      (check (list<-orfalse []) => [[]]))
    (test-case "accessors and lazy callbacks"
      (def (unexpected . args) (error "unexpected call" args))
      (check-exception (orfalse-ref #f) true)
      (check (orfalse-ref 0) => 0)
      (check (orfalse-get #f 42) => 42)
      (check (orfalse-get/default #f (lambda () 42)) => 42)
      (check (orfalse-get/default [] unexpected) => [])
      (check (map/orfalse unexpected #f) => #f)
      (check (map/orfalse 1+ 0) => 1)
      (check (bind/orfalse #f unexpected) => #f)
      (check (bind/orfalse 0 (lambda (_) #f)) => #f)
      (def seen [])
      (for-each/orfalse unexpected #f)
      (for-each/orfalse (lambda (x) (set! seen (cons x seen))) 0)
      (check seen => [0]))
    (test-case "list traversal stops at the first false result"
      (def seen [])
      (check (list-map/orfalse 1+ []) => [])
      (check (list-map/orfalse 1+ [1 2]) => [2 3])
      (check (list-map/orfalse (lambda (x) (set! seen (cons x seen)) x) [1 #f 2]) => #f)
      (check seen => [#f 1]))))
